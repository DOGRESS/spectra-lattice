;; Spectra Lattice - Quantum-inspired Blockchain Gaming Metaverse
;; Simplified implementation for core features

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-coordinates (err u105))

;; Data Variables
(define-data-var node-counter uint u0)
(define-data-var resource-generation-rate uint u10)

;; Data Maps
;; Lattice Node structure: stores hexagonal node properties
(define-map lattice-nodes
  { node-id: uint }
  {
    owner: principal,
    x-coord: int,
    y-coord: int,
    z-coord: int,
    energy-level: uint,
    frequency: uint,
    last-harvest: uint,
    active: bool
  }
)

;; Resource balances for each user
(define-map frequency-crystals
  { owner: principal }
  { balance: uint }
)

;; SPEC token balances
(define-map spec-tokens
  { owner: principal }
  { balance: uint }
)

;; Spectral Syndicates (groups of coordinated nodes)
(define-map syndicates
  { syndicate-id: uint }
  {
    leader: principal,
    bonus-multiplier: uint,
    member-count: uint,
    active: bool
  }
)

;; Node to Syndicate mapping
(define-map node-syndicate
  { node-id: uint }
  { syndicate-id: uint }
)

;; Governance proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    description: (string-ascii 256),
    votes-for: uint,
    votes-against: uint,
    executed: bool,
    block-height: uint
  }
)

;; Read-only functions

(define-read-only (get-node (node-id uint))
  (map-get? lattice-nodes { node-id: node-id })
)

(define-read-only (get-crystal-balance (owner principal))
  (default-to { balance: u0 } (map-get? frequency-crystals { owner: owner }))
)

(define-read-only (get-spec-balance (owner principal))
  (default-to { balance: u0 } (map-get? spec-tokens { owner: owner }))
)

(define-read-only (get-syndicate (syndicate-id uint))
  (map-get? syndicates { syndicate-id: syndicate-id })
)

(define-read-only (calculate-harvest-yield (node-id uint))
  (let
    (
      (node (unwrap! (get-node node-id) u0))
      (base-yield (var-get resource-generation-rate))
      (energy-multiplier (/ (get energy-level node) u10))
    )
    (* base-yield energy-multiplier)
  )
)

;; Public functions

;; Acquire a new Lattice Node
(define-public (acquire-node (x int) (y int) (z int) (initial-frequency uint))
  (let
    (
      (new-node-id (+ (var-get node-counter) u1))
      (current-block block-height)
    )
    (asserts! (and (>= x -1000) (<= x 1000)) err-invalid-coordinates)
    (asserts! (and (>= y -1000) (<= y 1000)) err-invalid-coordinates)
    (asserts! (and (>= z -10) (<= z 10)) err-invalid-coordinates)
    
    (map-set lattice-nodes
      { node-id: new-node-id }
      {
        owner: tx-sender,
        x-coord: x,
        y-coord: y,
        z-coord: z,
        energy-level: u100,
        frequency: initial-frequency,
        last-harvest: current-block,
        active: true
      }
    )
    
    (var-set node-counter new-node-id)
    (ok new-node-id)
  )
)

;; Harvest frequency crystals from a node
(define-public (harvest-node (node-id uint))
  (let
    (
      (node (unwrap! (get-node node-id) err-not-found))
      (current-block block-height)
      (blocks-elapsed (- current-block (get last-harvest node)))
      (yield (calculate-harvest-yield node-id))
      (total-harvest (* yield blocks-elapsed))
      (current-balance (get balance (get-crystal-balance tx-sender)))
    )
    (asserts! (is-eq (get owner node) tx-sender) err-unauthorized)
    (asserts! (get active node) err-unauthorized)
    
    ;; Update crystal balance
    (map-set frequency-crystals
      { owner: tx-sender }
      { balance: (+ current-balance total-harvest) }
    )
    
    ;; Update last harvest time
    (map-set lattice-nodes
      { node-id: node-id }
      (merge node { last-harvest: current-block })
    )
    
    (ok total-harvest)
  )
)

;; Tune node frequency (affects resource generation)
(define-public (tune-frequency (node-id uint) (new-frequency uint))
  (let
    (
      (node (unwrap! (get-node node-id) err-not-found))
    )
    (asserts! (is-eq (get owner node) tx-sender) err-unauthorized)
    (asserts! (get active node) err-unauthorized)
    
    (map-set lattice-nodes
      { node-id: node-id }
      (merge node { frequency: new-frequency })
    )
    
    (ok true)
  )
)

;; Create a Spectral Syndicate
(define-public (create-syndicate (syndicate-id uint))
  (begin
    (asserts! (is-none (get-syndicate syndicate-id)) err-already-exists)
    
    (map-set syndicates
      { syndicate-id: syndicate-id }
      {
        leader: tx-sender,
        bonus-multiplier: u120,
        member-count: u1,
        active: true
      }
    )
    
    (ok syndicate-id)
  )
)

;; Join a node to a syndicate
(define-public (join-syndicate (node-id uint) (syndicate-id uint))
  (let
    (
      (node (unwrap! (get-node node-id) err-not-found))
      (syndicate (unwrap! (get-syndicate syndicate-id) err-not-found))
    )
    (asserts! (is-eq (get owner node) tx-sender) err-unauthorized)
    (asserts! (get active syndicate) err-unauthorized)
    
    (map-set node-syndicate
      { node-id: node-id }
      { syndicate-id: syndicate-id }
    )
    
    (map-set syndicates
      { syndicate-id: syndicate-id }
      (merge syndicate { member-count: (+ (get member-count syndicate) u1) })
    )
    
    (ok true)
  )
)

;; Mint SPEC tokens (for testing - in production would be more restricted)
(define-public (mint-spec-tokens (amount uint))
  (let
    (
      (current-balance (get balance (get-spec-balance tx-sender)))
    )
    (map-set spec-tokens
      { owner: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok amount)
  )
)

;; Transfer SPEC tokens
(define-public (transfer-spec (recipient principal) (amount uint))
  (let
    (
      (sender-balance (get balance (get-spec-balance tx-sender)))
      (recipient-balance (get balance (get-spec-balance recipient)))
    )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    (map-set spec-tokens
      { owner: tx-sender }
      { balance: (- sender-balance amount) }
    )
    
    (map-set spec-tokens
      { owner: recipient }
      { balance: (+ recipient-balance amount) }
    )
    
    (ok true)
  )
)

;; Governance: Create proposal
(define-public (create-proposal (proposal-id uint) (description (string-ascii 256)))
  (let
    (
      (spec-balance (get balance (get-spec-balance tx-sender)))
    )
    (asserts! (>= spec-balance u100) err-insufficient-balance)
    (asserts! (is-none (map-get? proposals { proposal-id: proposal-id })) err-already-exists)
    
    (map-set proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        description: description,
        votes-for: u0,
        votes-against: u0,
        executed: false,
        block-height: block-height
      }
    )
    
    (ok proposal-id)
  )
)

;; Governance: Vote on proposal
(define-public (vote-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
      (voting-power (get balance (get-spec-balance tx-sender)))
    )
    (asserts! (> voting-power u0) err-insufficient-balance)
    (asserts! (not (get executed proposal)) err-unauthorized)
    
    (if vote-for
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-for: (+ (get votes-for proposal) voting-power) })
      )
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-against: (+ (get votes-against proposal) voting-power) })
      )
    )
    
    (ok true)
  )
)

;; Admin: Update resource generation rate
(define-public (set-generation-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set resource-generation-rate new-rate)
    (ok new-rate)
  )
)