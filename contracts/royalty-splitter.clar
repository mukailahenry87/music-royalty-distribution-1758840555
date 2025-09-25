;; Music Royalty Distribution Contract
;; Calculate and distribute music streaming royalties based on predefined agreements

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-SONG-NOT-FOUND (err u402))
(define-constant ERR-INVALID-PERCENTAGE (err u403))
(define-constant ERR-INSUFFICIENT-BALANCE (err u404))
(define-constant ERR-ALREADY-EXISTS (err u405))
(define-constant ERR-NO-RIGHTS (err u406))

(define-constant TOTAL-PERCENTAGE u10000) ;; 100.00%
(define-constant MIN-PLAY-RATE u1)

;; Data Variables
(define-data-var next-song-id uint u1)
(define-data-var total-songs uint u0)
(define-data-var total-plays uint u0)
(define-data-var total-royalties-distributed uint u0)

;; Data Maps
(define-map songs
  { song-id: uint }
  {
    title: (string-ascii 100),
    artist: (string-ascii 100),
    isrc: (string-ascii 20),
    total-plays: uint,
    total-royalties: uint,
    created-at: uint,
    active: bool
  }
)

(define-map rights-holders
  { song-id: uint, holder: principal }
  {
    role: (string-ascii 50),
    percentage: uint,
    earnings: uint,
    registered-at: uint
  }
)

(define-map streaming-data
  { song-id: uint, period: uint }
  {
    plays: uint,
    revenue: uint,
    timestamp: uint
  }
)

(define-map royalty-payments
  { payment-id: uint }
  {
    song-id: uint,
    recipient: principal,
    amount: uint,
    timestamp: uint
  }
)

(define-map payment-counter
  { dummy: uint }
  { next-id: uint }
)

;; Initialize payment counter
(map-set payment-counter { dummy: u0 } { next-id: u1 })

;; Private Functions
(define-private (get-next-payment-id)
  (let ((counter (default-to u1 (get next-id (map-get? payment-counter { dummy: u0 })))))
    (map-set payment-counter { dummy: u0 } { next-id: (+ counter u1) })
    counter
  )
)

(define-private (validate-percentages (song-id uint))
  (ok true) ;; Simplified for demo
)

;; Public Functions
(define-public (register-song (title (string-ascii 100)) (artist (string-ascii 100)) (isrc (string-ascii 20)))
  (let ((song-id (var-get next-song-id)))
    (map-set songs
      { song-id: song-id }
      {
        title: title,
        artist: artist,
        isrc: isrc,
        total-plays: u0,
        total-royalties: u0,
        created-at: stacks-block-height,
        active: true
      }
    )
    (var-set next-song-id (+ song-id u1))
    (var-set total-songs (+ (var-get total-songs) u1))
    (ok song-id)
  )
)

(define-public (add-rights-holder (song-id uint) (holder principal) (role (string-ascii 50)) (percentage uint))
  (let ((song-data (unwrap! (map-get? songs { song-id: song-id }) ERR-SONG-NOT-FOUND)))
    (asserts! (> percentage u0) ERR-INVALID-PERCENTAGE)
    (asserts! (<= percentage TOTAL-PERCENTAGE) ERR-INVALID-PERCENTAGE)
    
    (map-set rights-holders
      { song-id: song-id, holder: holder }
      {
        role: role,
        percentage: percentage,
        earnings: u0,
        registered-at: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (record-streaming-data (song-id uint) (plays uint) (revenue uint))
  (let 
    (
      (song-data (unwrap! (map-get? songs { song-id: song-id }) ERR-SONG-NOT-FOUND))
      (period (/ stacks-block-height u144)) ;; Daily periods
    )
    (map-set streaming-data
      { song-id: song-id, period: period }
      {
        plays: plays,
        revenue: revenue,
        timestamp: stacks-block-height
      }
    )
    
    ;; Update song totals
    (map-set songs
      { song-id: song-id }
      (merge song-data {
        total-plays: (+ (get total-plays song-data) plays),
        total-royalties: (+ (get total-royalties song-data) revenue)
      })
    )
    
    (var-set total-plays (+ (var-get total-plays) plays))
    (ok true)
  )
)

(define-public (distribute-royalties (song-id uint) (total-amount uint))
  (let ((song-data (unwrap! (map-get? songs { song-id: song-id }) ERR-SONG-NOT-FOUND)))
    (asserts! (> total-amount u0) ERR-INSUFFICIENT-BALANCE)
    (var-set total-royalties-distributed (+ (var-get total-royalties-distributed) total-amount))
    (ok total-amount)
  )
)

(define-public (claim-royalties (song-id uint))
  (let 
    (
      (holder tx-sender)
      (rights-data (unwrap! (map-get? rights-holders { song-id: song-id, holder: holder }) ERR-NO-RIGHTS))
      (earnings (get earnings rights-data))
    )
    (asserts! (> earnings u0) ERR-INSUFFICIENT-BALANCE)
    
    ;; Reset earnings after claim
    (map-set rights-holders
      { song-id: song-id, holder: holder }
      (merge rights-data { earnings: u0 })
    )
    
    ;; Record payment
    (let ((payment-id (get-next-payment-id)))
      (map-set royalty-payments
        { payment-id: payment-id }
        {
          song-id: song-id,
          recipient: holder,
          amount: earnings,
          timestamp: stacks-block-height
        }
      )
    )
    
    (ok earnings)
  )
)

;; Read-only Functions
(define-read-only (get-song (song-id uint))
  (map-get? songs { song-id: song-id })
)

(define-read-only (get-rights-holder (song-id uint) (holder principal))
  (map-get? rights-holders { song-id: song-id, holder: holder })
)

(define-read-only (get-streaming-data (song-id uint) (period uint))
  (map-get? streaming-data { song-id: song-id, period: period })
)

(define-read-only (get-royalty-payment (payment-id uint))
  (map-get? royalty-payments { payment-id: payment-id })
)

(define-read-only (get-platform-stats)
  {
    total-songs: (var-get total-songs),
    total-plays: (var-get total-plays),
    total-royalties-distributed: (var-get total-royalties-distributed)
  }
)

