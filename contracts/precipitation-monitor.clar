;; title: precipitation-monitor
;; version: 1.0.0
;; summary: Real-time rainfall measurement and severe weather alerts for outdoor events
;; description: Monitors precipitation levels and triggers automatic refunds when thresholds are exceeded

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_THRESHOLD (err u101))
(define-constant ERR_EVENT_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_TRIGGERED (err u103))
(define-constant ERR_INVALID_AMOUNT (err u104))
(define-constant ERR_INSUFFICIENT_FUNDS (err u105))
(define-constant MAX_RAINFALL_THRESHOLD u10000) ;; 100.00mm in hundredths
(define-constant MIN_RAINFALL_THRESHOLD u100)   ;; 1.00mm in hundredths

;; data vars
(define-data-var next-event-id uint u1)
(define-data-var contract-balance uint u0)
(define-data-var total-events uint u0)
(define-data-var total-payouts uint u0)

;; data maps
(define-map events
  { event-id: uint }
  {
    organizer: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    event-date: uint,
    rainfall-threshold: uint, ;; in hundredths of mm
    total-pool: uint,
    participants: uint,
    is-active: bool,
    payout-triggered: bool
  }
)

(define-map participants
  { event-id: uint, participant: principal }
  { amount-staked: uint, refunded: bool }
)

(define-map rainfall-data
  { event-id: uint, timestamp: uint }
  { rainfall-amount: uint, reporter: principal }
)

(define-map weather-reporters
  { reporter: principal }
  { is-authorized: bool, reports-count: uint }
)

;; private functions
(define-private (is-authorized-reporter (reporter principal))
  (default-to false 
    (get is-authorized (map-get? weather-reporters { reporter: reporter })))
)

(define-private (calculate-refund-amount (pool-total uint) (participant-stake uint) (total-participants uint))
  (if (is-eq total-participants u0)
    u0
    (/ (* participant-stake pool-total) (* total-participants participant-stake)))
)

(define-private (is-event-organizer (event-id uint) (caller principal))
  (match (map-get? events { event-id: event-id })
    event-data (is-eq (get organizer event-data) caller)
    false
  )
)

;; public functions
(define-public (register-event 
  (name (string-ascii 100))
  (location (string-ascii 100))
  (event-date uint)
  (rainfall-threshold uint)
  )
  (let 
    ((event-id (var-get next-event-id)))
    (asserts! (>= rainfall-threshold MIN_RAINFALL_THRESHOLD) ERR_INVALID_THRESHOLD)
    (asserts! (<= rainfall-threshold MAX_RAINFALL_THRESHOLD) ERR_INVALID_THRESHOLD)
    (asserts! (> event-date stacks-block-height) ERR_INVALID_THRESHOLD)
    
    (map-set events
      { event-id: event-id }
      {
        organizer: tx-sender,
        name: name,
        location: location,
        event-date: event-date,
        rainfall-threshold: rainfall-threshold,
        total-pool: u0,
        participants: u0,
        is-active: true,
        payout-triggered: false
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (var-set total-events (+ (var-get total-events) u1))
    (ok event-id)
  )
)

(define-public (join-event (event-id uint) (stake-amount uint))
  (let 
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
      (participant-data (map-get? participants { event-id: event-id, participant: tx-sender }))
    )
    (asserts! (get is-active event-data) ERR_EVENT_NOT_FOUND)
    (asserts! (> stake-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none participant-data) ERR_ALREADY_TRIGGERED)
    (asserts! (> (get event-date event-data) stacks-block-height) ERR_INVALID_THRESHOLD)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Record participant
    (map-set participants
      { event-id: event-id, participant: tx-sender }
      { amount-staked: stake-amount, refunded: false }
    )
    
    ;; Update event totals
    (map-set events
      { event-id: event-id }
      (merge event-data {
        total-pool: (+ (get total-pool event-data) stake-amount),
        participants: (+ (get participants event-data) u1)
      })
    )
    
    (var-set contract-balance (+ (var-get contract-balance) stake-amount))
    (ok true)
  )
)

(define-public (report-rainfall (event-id uint) (rainfall-amount uint) (timestamp uint))
  (let 
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
      (reporter-data (map-get? weather-reporters { reporter: tx-sender }))
    )
    (asserts! (is-authorized-reporter tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active event-data) ERR_EVENT_NOT_FOUND)
    (asserts! (not (get payout-triggered event-data)) ERR_ALREADY_TRIGGERED)
    
    ;; Record rainfall data
    (map-set rainfall-data
      { event-id: event-id, timestamp: timestamp }
      { rainfall-amount: rainfall-amount, reporter: tx-sender }
    )
    
    ;; Update reporter stats
    (map-set weather-reporters
      { reporter: tx-sender }
      (merge (default-to { is-authorized: false, reports-count: u0 } reporter-data) {
        reports-count: (+ (default-to u0 (get reports-count reporter-data)) u1)
      })
    )
    
    ;; Check if threshold exceeded and trigger payout
    (if (>= rainfall-amount (get rainfall-threshold event-data))
      (begin
        (map-set events
          { event-id: event-id }
          (merge event-data { payout-triggered: true })
        )
        (var-set total-payouts (+ (var-get total-payouts) u1))
        (ok { triggered: true, rainfall: rainfall-amount, threshold: (get rainfall-threshold event-data) })
      )
      (ok { triggered: false, rainfall: rainfall-amount, threshold: (get rainfall-threshold event-data) })
    )
  )
)

(define-public (claim-refund (event-id uint))
  (let 
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
      (participant-data (unwrap! (map-get? participants { event-id: event-id, participant: tx-sender }) ERR_UNAUTHORIZED))
    )
    (asserts! (get payout-triggered event-data) ERR_UNAUTHORIZED)
    (asserts! (not (get refunded participant-data)) ERR_ALREADY_TRIGGERED)
    
    (let 
      (
        (refund-amount (get amount-staked participant-data))
      )
      (asserts! (> refund-amount u0) ERR_INVALID_AMOUNT)
      
      ;; Transfer refund
      (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
      
      ;; Mark as refunded
      (map-set participants
        { event-id: event-id, participant: tx-sender }
        (merge participant-data { refunded: true })
      )
      
      (var-set contract-balance (- (var-get contract-balance) refund-amount))
      (ok refund-amount)
    )
  )
)

(define-public (authorize-weather-reporter (reporter principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set weather-reporters
      { reporter: reporter }
      { is-authorized: true, reports-count: u0 }
    )
    (ok true)
  )
)

(define-public (deactivate-event (event-id uint))
  (let 
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
    )
    (asserts! (is-event-organizer event-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active event-data) ERR_EVENT_NOT_FOUND)
    
    (map-set events
      { event-id: event-id }
      (merge event-data { is-active: false })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-event-info (event-id uint))
  (map-get? events { event-id: event-id })
)

(define-read-only (get-participant-info (event-id uint) (participant principal))
  (map-get? participants { event-id: event-id, participant: participant })
)

(define-read-only (get-rainfall-data (event-id uint) (timestamp uint))
  (map-get? rainfall-data { event-id: event-id, timestamp: timestamp })
)

(define-read-only (get-contract-stats)
  {
    total-events: (var-get total-events),
    total-payouts: (var-get total-payouts),
    contract-balance: (var-get contract-balance),
    next-event-id: (var-get next-event-id)
  }
)

(define-read-only (is-weather-reporter-authorized (reporter principal))
  (is-authorized-reporter reporter)
)

