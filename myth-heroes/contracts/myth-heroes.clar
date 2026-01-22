;; Myth Heroes - Forest Ecosystem Management Contract
;; A blockchain gaming ecosystem combining mythological creatures with environmental conservation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-role (err u104))

;; Data Variables
(define-data-var total-forests uint u0)
(define-data-var seed-token-supply uint u0)

;; Player roles
(define-constant role-myth-keeper u1)
(define-constant role-terra-shaper u2)
(define-constant role-guardian-coalition u3)

;; Data Maps
(define-map forests
  { forest-id: uint }
  {
    owner: principal,
    biodiversity-score: uint,
    creature-count: uint,
    last-updated: uint,
    environmental-impact: uint
  }
)

(define-map player-profiles
  { player: principal }
  {
    role: uint,
    total-seed-tokens: uint,
    forests-owned: uint,
    environmental-contribution: uint,
    voting-power: uint
  }
)

(define-map creatures
  { creature-id: uint }
  {
    forest-id: uint,
    species: (string-ascii 50),
    rarity: uint,
    creation-block: uint,
    owner: principal
  }
)

(define-map seed-balances
  { holder: principal }
  { balance: uint }
)

;; Read-only functions
(define-read-only (get-forest (forest-id uint))
  (map-get? forests { forest-id: forest-id })
)

(define-read-only (get-player-profile (player principal))
  (map-get? player-profiles { player: player })
)

(define-read-only (get-seed-balance (holder principal))
  (default-to { balance: u0 } (map-get? seed-balances { holder: holder }))
)

(define-read-only (get-total-forests)
  (var-get total-forests)
)

(define-read-only (get-creature (creature-id uint))
  (map-get? creatures { creature-id: creature-id })
)

;; Public functions

;; Initialize player profile with role selection
(define-public (create-player-profile (role uint))
  (let ((player tx-sender))
    (asserts! (or (is-eq role role-myth-keeper)
                  (is-eq role role-terra-shaper)
                  (is-eq role role-guardian-coalition))
              err-invalid-role)
    (asserts! (is-none (map-get? player-profiles { player: player }))
              err-already-exists)
    (ok (map-set player-profiles
      { player: player }
      {
        role: role,
        total-seed-tokens: u0,
        forests-owned: u0,
        environmental-contribution: u0,
        voting-power: u0
      }
    ))
  )
)

;; Create a new forest NFT plot
(define-public (create-forest)
  (let
    (
      (forest-id (+ (var-get total-forests) u1))
      (player tx-sender)
    )
    (update-player-forest-count player u1)
    (map-set forests
      { forest-id: forest-id }
      {
        owner: player,
        biodiversity-score: u0,
        creature-count: u0,
        last-updated: block-height,
        environmental-impact: u0
      }
    )
    (var-set total-forests forest-id)
    (ok forest-id)
  )
)

;; Add a creature to a forest
(define-public (spawn-creature (forest-id uint) (creature-id uint) (species (string-ascii 50)) (rarity uint))
  (let
    (
      (forest (unwrap! (get-forest forest-id) err-not-found))
      (player tx-sender)
    )
    (asserts! (is-eq (get owner forest) player) err-owner-only)
    (map-set creatures
      { creature-id: creature-id }
      {
        forest-id: forest-id,
        species: species,
        rarity: rarity,
        creation-block: block-height,
        owner: player
      }
    )
    (map-set forests
      { forest-id: forest-id }
      (merge forest { creature-count: (+ (get creature-count forest) u1) })
    )
    (ok creature-id)
  )
)

;; Update biodiversity score and environmental impact
(define-public (update-ecosystem-health (forest-id uint) (biodiversity-delta uint) (impact-delta uint))
  (let
    (
      (forest (unwrap! (get-forest forest-id) err-not-found))
      (player tx-sender)
    )
    (asserts! (is-eq (get owner forest) player) err-owner-only)
    (map-set forests
      { forest-id: forest-id }
      {
        owner: (get owner forest),
        biodiversity-score: (+ (get biodiversity-score forest) biodiversity-delta),
        creature-count: (get creature-count forest),
        last-updated: block-height,
        environmental-impact: (+ (get environmental-impact forest) impact-delta)
      }
    )
    (update-voting-power player impact-delta)
    (ok true)
  )
)

;; Reward SEED tokens for environmental stewardship
(define-public (mint-seed-tokens (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let
      (
        (current-balance (get balance (get-seed-balance recipient)))
      )
      (map-set seed-balances
        { holder: recipient }
        { balance: (+ current-balance amount) }
      )
      (var-set seed-token-supply (+ (var-get seed-token-supply) amount))
      (ok amount)
    )
  )
)

;; Transfer SEED tokens
(define-public (transfer-seed (amount uint) (recipient principal))
  (let
    (
      (sender tx-sender)
      (sender-balance (get balance (get-seed-balance sender)))
    )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    (map-set seed-balances
      { holder: sender }
      { balance: (- sender-balance amount) }
    )
    (map-set seed-balances
      { holder: recipient }
      { balance: (+ (get balance (get-seed-balance recipient)) amount) }
    )
    (ok true)
  )
)

;; Private functions
(define-private (update-player-forest-count (player principal) (increment uint))
  (let
    (
      (profile (default-to
        { role: u0, total-seed-tokens: u0, forests-owned: u0, environmental-contribution: u0, voting-power: u0 }
        (map-get? player-profiles { player: player })
      ))
    )
    (map-set player-profiles
      { player: player }
      (merge profile { forests-owned: (+ (get forests-owned profile) increment) })
    )
  )
)

(define-private (update-voting-power (player principal) (impact-delta uint))
  (let
    (
      (profile (default-to
        { role: u0, total-seed-tokens: u0, forests-owned: u0, environmental-contribution: u0, voting-power: u0 }
        (map-get? player-profiles { player: player })
      ))
    )
    (map-set player-profiles
      { player: player }
      (merge profile {
        environmental-contribution: (+ (get environmental-contribution profile) impact-delta),
        voting-power: (+ (get voting-power profile) impact-delta)
      })
    )
  )
)