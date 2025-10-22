;; STARK-VECTORA Music Rights Management Platform
;; A blockchain-based platform for tokenizing and managing music rights

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-percentage (err u104))
(define-constant err-insufficient-balance (err u105))

;; Data Variables
(define-data-var next-song-id uint u1)
(define-data-var next-vector-id uint u1)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; Vector Right Types
(define-constant vector-composition u1)
(define-constant vector-performance u2)
(define-constant vector-master-recording u3)
(define-constant vector-remix-derivative u4)
(define-constant vector-geographic-license u5)

;; Data Maps

;; Song Registry
(define-map songs
  { song-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    audio-fingerprint: (string-ascii 64),
    creation-timestamp: uint,
    total-streams: uint,
    active: bool
  }
)

;; Vector Rights
(define-map vector-rights
  { vector-id: uint }
  {
    song-id: uint,
    vector-type: uint,
    owner: principal,
    ownership-percentage: uint, ;; out of 10000 (basis points for precision)
    territory: (optional (string-ascii 10)), ;; ISO country code
    created-at: uint
  }
)

;; Song to Vector mapping (to track all vectors for a song)
(define-map song-vectors
  { song-id: uint, vector-type: uint }
  { vector-ids: (list 100 uint) }
)

;; Creator Reputation Scores
(define-map creator-reputation
  { creator: principal }
  {
    score: uint,
    verified-works: uint,
    multiplier: uint ;; out of 100 (100 = 1x, 150 = 1.5x)
  }
)

;; Revenue Pool per Song
(define-map revenue-pools
  { song-id: uint }
  { balance: uint }
)

;; Streaming Revenue Distribution
(define-map pending-distributions
  { vector-id: uint }
  { amount: uint }
)

;; Read-only functions

(define-read-only (get-song (song-id uint))
  (map-get? songs { song-id: song-id })
)

(define-read-only (get-vector-right (vector-id uint))
  (map-get? vector-rights { vector-id: vector-id })
)

(define-read-only (get-creator-reputation (creator principal))
  (default-to
    { score: u0, verified-works: u0, multiplier: u100 }
    (map-get? creator-reputation { creator: creator })
  )
)

(define-read-only (get-revenue-pool (song-id uint))
  (default-to
    u0
    (get balance (map-get? revenue-pools { song-id: song-id }))
  )
)

(define-read-only (get-pending-distribution (vector-id uint))
  (default-to
    u0
    (get amount (map-get? pending-distributions { vector-id: vector-id }))
  )
)

(define-read-only (get-next-song-id)
  (var-get next-song-id)
)

(define-read-only (get-next-vector-id)
  (var-get next-vector-id)
)

;; Public functions

;; Register a new song with Proof-of-Creation
(define-public (register-song 
  (title (string-ascii 100))
  (audio-fingerprint (string-ascii 64)))
  (let
    (
      (song-id (var-get next-song-id))
      (creator tx-sender)
      (timestamp block-height)
    )
    (asserts! (is-none (map-get? songs { song-id: song-id })) err-already-exists)
    
    ;; Register the song
    (map-set songs
      { song-id: song-id }
      {
        creator: creator,
        title: title,
        audio-fingerprint: audio-fingerprint,
        creation-timestamp: timestamp,
        total-streams: u0,
        active: true
      }
    )
    
    ;; Initialize revenue pool
    (map-set revenue-pools
      { song-id: song-id }
      { balance: u0 }
    )
    
    ;; Update creator reputation
    (update-creator-reputation creator)
    
    ;; Increment song ID
    (var-set next-song-id (+ song-id u1))
    
    (ok song-id)
  )
)

;; Mint a Vector Right for a song
(define-public (mint-vector-right
  (song-id uint)
  (vector-type uint)
  (owner principal)
  (ownership-percentage uint)
  (territory (optional (string-ascii 10))))
  (let
    (
      (vector-id (var-get next-vector-id))
      (song-data (unwrap! (map-get? songs { song-id: song-id }) err-not-found))
    )
    ;; Only song creator can mint initial vectors
    (asserts! (is-eq tx-sender (get creator song-data)) err-unauthorized)
    
    ;; Validate ownership percentage (max 10000 basis points = 100%)
    (asserts! (<= ownership-percentage u10000) err-invalid-percentage)
    
    ;; Create the vector right
    (map-set vector-rights
      { vector-id: vector-id }
      {
        song-id: song-id,
        vector-type: vector-type,
        owner: owner,
        ownership-percentage: ownership-percentage,
        territory: territory,
        created-at: block-height
      }
    )
    
    ;; Initialize pending distribution
    (map-set pending-distributions
      { vector-id: vector-id }
      { amount: u0 }
    )
    
    ;; Increment vector ID
    (var-set next-vector-id (+ vector-id u1))
    
    (ok vector-id)
  )
)

;; Transfer vector right ownership
(define-public (transfer-vector-right
  (vector-id uint)
  (new-owner principal))
  (let
    (
      (vector-data (unwrap! (map-get? vector-rights { vector-id: vector-id }) err-not-found))
    )
    ;; Only current owner can transfer
    (asserts! (is-eq tx-sender (get owner vector-data)) err-unauthorized)
    
    ;; Update ownership
    (map-set vector-rights
      { vector-id: vector-id }
      (merge vector-data { owner: new-owner })
    )
    
    (ok true)
  )
)

;; Add streaming revenue to song's pool
(define-public (add-streaming-revenue
  (song-id uint)
  (amount uint))
  (let
    (
      (song-data (unwrap! (map-get? songs { song-id: song-id }) err-not-found))
      (current-pool (get-revenue-pool song-id))
      (platform-fee (/ (* amount (var-get platform-fee-percentage)) u100))
      (net-amount (- amount platform-fee))
    )
    ;; Update revenue pool
    (map-set revenue-pools
      { song-id: song-id }
      { balance: (+ current-pool net-amount) }
    )
    
    ;; Update stream count
    (map-set songs
      { song-id: song-id }
      (merge song-data { total-streams: (+ (get total-streams song-data) u1) })
    )
    
    (ok true)
  )
)

;; Distribute revenue to a specific vector holder
(define-public (distribute-to-vector
  (vector-id uint))
  (let
    (
      (vector-data (unwrap! (map-get? vector-rights { vector-id: vector-id }) err-not-found))
      (song-id (get song-id vector-data))
      (pool-balance (get-revenue-pool song-id))
      (ownership-pct (get ownership-percentage vector-data))
      (distribution-amount (/ (* pool-balance ownership-pct) u10000))
      (creator-rep (get-creator-reputation (get owner vector-data)))
      (multiplier (get multiplier creator-rep))
      (final-amount (/ (* distribution-amount multiplier) u100))
    )
    (asserts! (> pool-balance u0) err-insufficient-balance)
    
    ;; Update pending distribution
    (map-set pending-distributions
      { vector-id: vector-id }
      { amount: final-amount }
    )
    
    ;; Deduct from pool
    (map-set revenue-pools
      { song-id: song-id }
      { balance: (- pool-balance distribution-amount) }
    )
    
    (ok final-amount)
  )
)

;; Claim pending distribution
(define-public (claim-distribution
  (vector-id uint))
  (let
    (
      (vector-data (unwrap! (map-get? vector-rights { vector-id: vector-id }) err-not-found))
      (pending-amount (get-pending-distribution vector-id))
    )
    ;; Only vector owner can claim
    (asserts! (is-eq tx-sender (get owner vector-data)) err-unauthorized)
    (asserts! (> pending-amount u0) err-insufficient-balance)
    
    ;; Reset pending distribution
    (map-set pending-distributions
      { vector-id: vector-id }
      { amount: u0 }
    )
    
    ;; In a real implementation, this would transfer STX tokens
    ;; For now, we just track the claim
    (ok pending-amount)
  )
)

;; Update creator reputation (internal helper)
(define-private (update-creator-reputation (creator principal))
  (let
    (
      (current-rep (get-creator-reputation creator))
      (new-verified-works (+ (get verified-works current-rep) u1))
      (new-score (+ (get score current-rep) u10))
      (new-multiplier (calculate-multiplier new-score))
    )
    (map-set creator-reputation
      { creator: creator }
      {
        score: new-score,
        verified-works: new-verified-works,
        multiplier: new-multiplier
      }
    )
  )
)

;; Calculate reputation multiplier
(define-private (calculate-multiplier (score uint))
  (if (>= score u100)
    u150  ;; 1.5x for high reputation
    (if (>= score u50)
      u125  ;; 1.25x for medium reputation
      u100  ;; 1.0x base multiplier
    )
  )
)

;; Admin: Update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-percentage) ;; Max 20% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Admin: Deactivate a song (in case of copyright issues)
(define-public (deactivate-song (song-id uint))
  (let
    (
      (song-data (unwrap! (map-get? songs { song-id: song-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set songs
      { song-id: song-id }
      (merge song-data { active: false })
    )
    
    (ok true)
  )
)
