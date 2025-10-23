;; Art Registry - Authentication and Ownership Tracking
;; Manages artwork registration, authentication, and ownership transfers

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-EXPERT (err u103))
(define-constant ERR-NOT-OWNER (err u104))
(define-constant ERR-NOT-VERIFIED (err u105))
(define-constant ERR-INVALID-DATA (err u106))

;; Data Variables
(define-data-var artwork-counter uint u0)
(define-data-var expert-counter uint u0)
(define-data-var transfer-counter uint u0)

;; Data Maps

;; Artwork registry
(define-map artworks
  { artwork-id: uint }
  {
    title: (string-ascii 100),
    artist: (string-ascii 100),
    creation-year: uint,
    medium: (string-ascii 50),
    dimensions: (string-ascii 50),
    image-hash: (string-ascii 64),
    current-owner: principal,
    registered-by: principal,
    registered-at: uint,
    verified: bool,
    active: bool
  }
)

;; Certified experts
(define-map experts
  { expert: principal }
  {
    expert-id: uint,
    expert-name: (string-ascii 100),
    credentials: (string-ascii 200),
    registered-at: uint,
    verifications-count: uint,
    active: bool
  }
)

;; Artwork verifications by experts
(define-map verifications
  { artwork-id: uint, expert: principal }
  {
    verified-at: uint,
    authenticity-score: uint,
    notes: (string-ascii 200),
    signature-hash: (string-ascii 64)
  }
)

;; Ownership history/transfers
(define-map ownership-history
  { transfer-id: uint }
  {
    artwork-id: uint,
    from-owner: principal,
    to-owner: principal,
    transfer-date: uint,
    sale-price: uint,
    transfer-type: (string-ascii 20)
  }
)

;; Provenance tracking
(define-map provenance
  { artwork-id: uint, sequence: uint }
  {
    owner: principal,
    acquisition-date: uint,
    acquisition-method: (string-ascii 50),
    notes: (string-ascii 200)
  }
)

;; Artwork Management Functions

;; Register new artwork
(define-public (register-artwork
  (title (string-ascii 100))
  (artist (string-ascii 100))
  (creation-year uint)
  (medium (string-ascii 50))
  (dimensions (string-ascii 50))
  (image-hash (string-ascii 64)))
  (let
    (
      (new-id (+ (var-get artwork-counter) u1))
    )
    (asserts! (> (len title) u0) ERR-INVALID-DATA)
    (asserts! (> (len artist) u0) ERR-INVALID-DATA)
    (asserts! (> (len image-hash) u0) ERR-INVALID-DATA)
    
    (var-set artwork-counter new-id)
    (map-set artworks
      { artwork-id: new-id }
      {
        title: title,
        artist: artist,
        creation-year: creation-year,
        medium: medium,
        dimensions: dimensions,
        image-hash: image-hash,
        current-owner: tx-sender,
        registered-by: tx-sender,
        registered-at: block-height,
        verified: false,
        active: true
      }
    )
    (map-set provenance
      { artwork-id: new-id, sequence: u1 }
      {
        owner: tx-sender,
        acquisition-date: block-height,
        acquisition-method: "original-registration",
        notes: "Initial registration by owner"
      }
    )
    (ok new-id)
  )
)

;; Expert Management Functions

;; Register as art expert
(define-public (register-expert
  (expert-name (string-ascii 100))
  (credentials (string-ascii 200)))
  (let
    (
      (existing-expert (map-get? experts { expert: tx-sender }))
      (new-expert-id (+ (var-get expert-counter) u1))
    )
    (asserts! (is-none existing-expert) ERR-ALREADY-EXISTS)
    (asserts! (> (len expert-name) u0) ERR-INVALID-DATA)
    (asserts! (> (len credentials) u0) ERR-INVALID-DATA)
    
    (var-set expert-counter new-expert-id)
    (map-set experts
      { expert: tx-sender }
      {
        expert-id: new-expert-id,
        expert-name: expert-name,
        credentials: credentials,
        registered-at: block-height,
        verifications-count: u0,
        active: true
      }
    )
    (ok new-expert-id)
  )
)

;; Verification Functions

;; Expert verifies artwork
(define-public (verify-artwork
  (artwork-id uint)
  (authenticity-score uint)
  (notes (string-ascii 200))
  (signature-hash (string-ascii 64)))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND))
      (expert-info (unwrap! (map-get? experts { expert: tx-sender }) ERR-INVALID-EXPERT))
      (existing-verification (map-get? verifications { artwork-id: artwork-id, expert: tx-sender }))
    )
    (asserts! (get active expert-info) ERR-INVALID-EXPERT)
    (asserts! (is-none existing-verification) ERR-ALREADY-EXISTS)
    (asserts! (<= authenticity-score u100) ERR-INVALID-DATA)
    
    (map-set verifications
      { artwork-id: artwork-id, expert: tx-sender }
      {
        verified-at: block-height,
        authenticity-score: authenticity-score,
        notes: notes,
        signature-hash: signature-hash
      }
    )
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork { verified: true })
    )
    (map-set experts
      { expert: tx-sender }
      (merge expert-info {
        verifications-count: (+ (get verifications-count expert-info) u1)
      })
    )
    (ok true)
  )
)

;; Ownership Transfer Functions

;; Transfer artwork ownership
(define-public (transfer-artwork
  (artwork-id uint)
  (new-owner principal)
  (sale-price uint)
  (transfer-type (string-ascii 20)))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND))
      (current-sequence (get-provenance-sequence artwork-id))
      (new-transfer-id (+ (var-get transfer-counter) u1))
    )
    (asserts! (is-eq tx-sender (get current-owner artwork)) ERR-NOT-OWNER)
    (asserts! (get active artwork) ERR-NOT-FOUND)
    
    (var-set transfer-counter new-transfer-id)
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork { current-owner: new-owner })
    )
    (map-set ownership-history
      { transfer-id: new-transfer-id }
      {
        artwork-id: artwork-id,
        from-owner: tx-sender,
        to-owner: new-owner,
        transfer-date: block-height,
        sale-price: sale-price,
        transfer-type: transfer-type
      }
    )
    (map-set provenance
      { artwork-id: artwork-id, sequence: (+ current-sequence u1) }
      {
        owner: new-owner,
        acquisition-date: block-height,
        acquisition-method: transfer-type,
        notes: "Ownership transferred"
      }
    )
    (ok new-transfer-id)
  )
)

;; Update artwork information (owner only)
(define-public (update-artwork-info
  (artwork-id uint)
  (new-image-hash (string-ascii 64)))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get current-owner artwork)) ERR-NOT-OWNER)
    (asserts! (> (len new-image-hash) u0) ERR-INVALID-DATA)
    
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork { image-hash: new-image-hash })
    )
    (ok true)
  )
)

;; Deactivate artwork (owner only)
(define-public (deactivate-artwork (artwork-id uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get current-owner artwork)) ERR-NOT-OWNER)
    
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork { active: false })
    )
    (ok true)
  )
)

;; Private Helper Functions

(define-private (get-provenance-sequence (artwork-id uint))
  (match (map-get? provenance { artwork-id: artwork-id, sequence: u1 })
    entry u1
    u0
  )
)

;; Read-Only Functions

(define-read-only (get-artwork (artwork-id uint))
  (map-get? artworks { artwork-id: artwork-id })
)

(define-read-only (get-expert (expert principal))
  (map-get? experts { expert: expert })
)

(define-read-only (get-verification (artwork-id uint) (expert principal))
  (map-get? verifications { artwork-id: artwork-id, expert: expert })
)

(define-read-only (get-transfer (transfer-id uint))
  (map-get? ownership-history { transfer-id: transfer-id })
)

(define-read-only (get-provenance-entry (artwork-id uint) (sequence-num uint))
  (map-get? provenance { artwork-id: artwork-id, sequence: sequence-num })
)

(define-read-only (get-current-owner (artwork-id uint))
  (match (map-get? artworks { artwork-id: artwork-id })
    artwork (ok (get current-owner artwork))
    ERR-NOT-FOUND
  )
)

(define-read-only (is-verified (artwork-id uint))
  (match (map-get? artworks { artwork-id: artwork-id })
    artwork (ok (get verified artwork))
    ERR-NOT-FOUND
  )
)

(define-read-only (is-expert (address principal))
  (is-some (map-get? experts { expert: address }))
)

(define-read-only (get-stats)
  (ok {
    total-artworks: (var-get artwork-counter),
    total-experts: (var-get expert-counter),
    total-transfers: (var-get transfer-counter)
  })
)

(define-read-only (get-artwork-info (artwork-id uint))
  (match (map-get? artworks { artwork-id: artwork-id })
    artwork (ok {
      title: (get title artwork),
      artist: (get artist artwork),
      current-owner: (get current-owner artwork),
      verified: (get verified artwork),
      active: (get active artwork)
    })
    ERR-NOT-FOUND
  )
)

