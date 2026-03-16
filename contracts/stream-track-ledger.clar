;; StreamTrack - On-Chain Music Distribution Ledger
;; Transparent play count tracking for fair artist compensation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-invalid-duration (err u106))
(define-constant err-invalid-rate (err u107))
(define-constant err-track-inactive (err u108))
(define-constant err-artist-not-verified (err u109))
(define-constant err-invalid-name (err u110))

;; Data Variables
(define-data-var platform-fee-percentage uint u5)
(define-data-var base-rate-per-play uint u100)
(define-data-var total-plays uint u0)
(define-data-var total-artists uint u0)
(define-data-var total-tracks uint u0)
(define-data-var platform-balance uint u0)
(define-data-var minimum-withdrawal uint u1000)

;; Data Maps
(define-map artists
  principal
  {
    name: (string-ascii 64),
    verified: bool,
    total-tracks: uint,
    total-plays: uint,
    total-earnings: uint,
    withdrawn: uint,
    registration-block: uint,
    active: bool
  }
)

(define-map tracks
  uint
  {
    artist: principal,
    title: (string-ascii 128),
    duration: uint,
    price-per-play: uint,
    total-plays: uint,
    total-revenue: uint,
    creation-block: uint,
    active: bool,
    genre: (string-ascii 32)
  }
)

(define-map user-plays
  { user: principal, track-id: uint }
  {
    play-count: uint,
    last-played: uint,
    total-spent: uint
  }
)

(define-map artist-track-ids
  { artist: principal, index: uint }
  uint
)

(define-map user-listening-history
  { user: principal, index: uint }
  {
    track-id: uint,
    timestamp: uint
  }
)

(define-map user-history-count
  principal
  uint
)

(define-map track-daily-plays
  { track-id: uint, day: uint }
  uint
)

(define-map artist-earnings
  principal
  uint
)

;; Private Functions
(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u100)
)

(define-private (calculate-artist-payment (amount uint))
  (- amount (calculate-platform-fee amount))
)

(define-private (get-current-day)
  (/ stacks-block-height u144)
)

;; Read-Only Functions
(define-read-only (get-artist (artist principal))
  (map-get? artists artist)
)

(define-read-only (get-track (track-id uint))
  (map-get? tracks track-id)
)

(define-read-only (get-user-plays (user principal) (track-id uint))
  (default-to
    { play-count: u0, last-played: u0, total-spent: u0 }
    (map-get? user-plays { user: user, track-id: track-id })
  )
)

(define-read-only (get-platform-stats)
  {
    total-plays: (var-get total-plays),
    total-artists: (var-get total-artists),
    total-tracks: (var-get total-tracks),
    platform-balance: (var-get platform-balance),
    base-rate: (var-get base-rate-per-play),
    platform-fee: (var-get platform-fee-percentage)
  }
)

(define-read-only (get-artist-earnings (artist principal))
  (default-to u0 (map-get? artist-earnings artist))
)

(define-read-only (get-artist-available-balance (artist principal))
  (match (map-get? artists artist)
    artist-data
      (- (get total-earnings artist-data) (get withdrawn artist-data))
    u0
  )
)

(define-read-only (get-track-daily-plays (track-id uint) (day uint))
  (default-to u0 (map-get? track-daily-plays { track-id: track-id, day: day }))
)

(define-read-only (get-user-history-entry (user principal) (index uint))
  (map-get? user-listening-history { user: user, index: index })
)

(define-read-only (get-user-total-history (user principal))
  (default-to u0 (map-get? user-history-count user))
)

(define-read-only (is-artist-verified (artist principal))
  (match (map-get? artists artist)
    artist-data (get verified artist-data)
    false
  )
)

(define-read-only (get-artist-track-id (artist principal) (index uint))
  (map-get? artist-track-ids { artist: artist, index: index })
)

;; Public Functions

;; Register as an artist on the platform
(define-public (register-artist (name (string-ascii 64)))
  (let
    (
      (caller tx-sender)
    )
    (asserts! (> (len name) u0) err-invalid-name)
    (asserts! (is-none (map-get? artists caller)) err-already-exists)
    (map-set artists caller {
      name: name,
      verified: false,
      total-tracks: u0,
      total-plays: u0,
      total-earnings: u0,
      withdrawn: u0,
      registration-block: stacks-block-height,
      active: true
    })
    (var-set total-artists (+ (var-get total-artists) u1))
    (ok true)
  )
)

;; Verify an artist (admin only)
(define-public (verify-artist (artist principal))
  (let
    (
      (artist-data (unwrap! (map-get? artists artist) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set artists artist (merge artist-data { verified: true }))
    (ok true)
  )
)

;; Register a new track
(define-public (register-track 
  (title (string-ascii 128))
  (duration uint)
  (price-per-play uint)
  (genre (string-ascii 32))
)
  (let
    (
      (caller tx-sender)
      (artist-data (unwrap! (map-get? artists caller) err-unauthorized))
      (track-id (+ (var-get total-tracks) u1))
    )
    (asserts! (get active artist-data) err-unauthorized)
    (asserts! (> duration u0) err-invalid-duration)
    (asserts! (> price-per-play u0) err-invalid-rate)
    (asserts! (> (len title) u0) err-invalid-name)
    
    (map-set tracks track-id {
      artist: caller,
      title: title,
      duration: duration,
      price-per-play: price-per-play,
      total-plays: u0,
      total-revenue: u0,
      creation-block: stacks-block-height,
      active: true,
      genre: genre
    })
    
    (map-set artist-track-ids 
      { artist: caller, index: (get total-tracks artist-data) }
      track-id
    )
    
    (map-set artists caller 
      (merge artist-data { total-tracks: (+ (get total-tracks artist-data) u1) })
    )
    
    (var-set total-tracks track-id)
    (ok track-id)
  )
)

;; Record a play for a track
(define-public (play-track (track-id uint))
  (let
    (
      (caller tx-sender)
      (track-data (unwrap! (map-get? tracks track-id) err-not-found))
      (artist-data (unwrap! (map-get? artists (get artist track-data)) err-not-found))
      (play-price (get price-per-play track-data))
      (platform-fee (calculate-platform-fee play-price))
      (artist-payment (calculate-artist-payment play-price))
      (current-day (get-current-day))
      (user-play-data (get-user-plays caller track-id))
      (user-history-idx (default-to u0 (map-get? user-history-count caller)))
    )
    (asserts! (get active track-data) err-track-inactive)
    (asserts! (get active artist-data) err-unauthorized)
    
    ;; Update track stats
    (map-set tracks track-id (merge track-data {
      total-plays: (+ (get total-plays track-data) u1),
      total-revenue: (+ (get total-revenue track-data) play-price)
    }))
    
    ;; Update artist stats
    (map-set artists (get artist track-data) (merge artist-data {
      total-plays: (+ (get total-plays artist-data) u1),
      total-earnings: (+ (get total-earnings artist-data) artist-payment)
    }))
    
    ;; Update user play stats
    (map-set user-plays 
      { user: caller, track-id: track-id }
      {
        play-count: (+ (get play-count user-play-data) u1),
        last-played: stacks-block-height,
        total-spent: (+ (get total-spent user-play-data) play-price)
      }
    )
    
    ;; Update daily plays
    (map-set track-daily-plays
      { track-id: track-id, day: current-day }
      (+ (get-track-daily-plays track-id current-day) u1)
    )
    
    ;; Add to user listening history
    (map-set user-listening-history
      { user: caller, index: user-history-idx }
      { track-id: track-id, timestamp: stacks-block-height }
    )
    (map-set user-history-count caller (+ user-history-idx u1))
    
    ;; Update artist earnings map
    (map-set artist-earnings
      (get artist track-data)
      (+ (get-artist-earnings (get artist track-data)) artist-payment)
    )
    
    ;; Update global stats
    (var-set total-plays (+ (var-get total-plays) u1))
    (var-set platform-balance (+ (var-get platform-balance) platform-fee))
    
    (ok true)
  )
)

;; Withdraw earnings for artists
(define-public (withdraw-earnings (amount uint))
  (let
    (
      (caller tx-sender)
      (artist-data (unwrap! (map-get? artists caller) err-unauthorized))
      (available-balance (- (get total-earnings artist-data) (get withdrawn artist-data)))
    )
    (asserts! (get active artist-data) err-unauthorized)
    (asserts! (>= available-balance amount) err-insufficient-balance)
    (asserts! (>= amount (var-get minimum-withdrawal)) err-invalid-amount)
    
    (map-set artists caller 
      (merge artist-data { withdrawn: (+ (get withdrawn artist-data) amount) })
    )
    
    (ok amount)
  )
)

;; Update track status
(define-public (toggle-track-status (track-id uint) (active bool))
  (let
    (
      (track-data (unwrap! (map-get? tracks track-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get artist track-data)) err-unauthorized)
    (map-set tracks track-id (merge track-data { active: active }))
    (ok true)
  )
)

;; Update artist status (admin only)
(define-public (toggle-artist-status (artist principal) (active bool))
  (let
    (
      (artist-data (unwrap! (map-get? artists artist) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set artists artist (merge artist-data { active: active }))
    (ok true)
  )
)

;; Update platform fee percentage (admin only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-amount)
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Update base rate per play (admin only)
(define-public (set-base-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-rate u0) err-invalid-rate)
    (var-set base-rate-per-play new-rate)
    (ok true)
  )
)

;; Update minimum withdrawal amount (admin only)
(define-public (set-minimum-withdrawal (new-minimum uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-minimum u0) err-invalid-amount)
    (var-set minimum-withdrawal new-minimum)
    (ok true)
  )
)

;; Withdraw platform fees (admin only)
(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount (var-get platform-balance)) err-insufficient-balance)
    (var-set platform-balance (- (var-get platform-balance) amount))
    (ok amount)
  )
)


