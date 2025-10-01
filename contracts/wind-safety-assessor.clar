;; title: wind-safety-assessor
;; version: 1.0.0
;; summary: Wind speed monitoring for stage and structure safety thresholds
;; description: Tracks wind conditions and enforces safety protocols for outdoor events

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_THRESHOLD (err u201))
(define-constant ERR_VENUE_NOT_FOUND (err u202))
(define-constant ERR_ALREADY_TRIGGERED (err u203))
(define-constant ERR_INVALID_WIND_SPEED (err u204))
(define-constant ERR_VENUE_NOT_ACTIVE (err u205))
(define-constant MAX_WIND_THRESHOLD u15000) ;; 150.00 mph in hundredths
(define-constant MIN_WIND_THRESHOLD u500)   ;; 5.00 mph in hundredths
(define-constant CRITICAL_WIND_SPEED u7500) ;; 75.00 mph - immediate evacuation
(define-constant HIGH_WIND_ALERT u4500)     ;; 45.00 mph - caution threshold

;; data vars
(define-data-var next-venue-id uint u1)
(define-data-var total-venues uint u0)
(define-data-var total-alerts uint u0)
(define-data-var total-evacuations uint u0)
(define-data-var emergency-contacts uint u0)

;; data maps
(define-map venues
  { venue-id: uint }
  {
    operator: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    max-capacity: uint,
    wind-threshold: uint, ;; in hundredths of mph
    structure-type: (string-ascii 50),
    is-active: bool,
    emergency-triggered: bool,
    last-inspection: uint
  }
)

(define-map wind-measurements
  { venue-id: uint, timestamp: uint }
  {
    wind-speed: uint, ;; current wind speed in hundredths of mph
    wind-gust: uint,  ;; maximum gust speed in hundredths of mph
    wind-direction: uint, ;; degrees 0-360
    reporter: principal,
    alert-level: (string-ascii 20)
  }
)

(define-map safety-inspectors
  { inspector: principal }
  { is-authorized: bool, inspections-count: uint, specialty: (string-ascii 50) }
)

(define-map emergency-alerts
  { venue-id: uint, alert-timestamp: uint }
  {
    alert-type: (string-ascii 30),
    wind-speed: uint,
    affected-capacity: uint,
    action-required: (string-ascii 100),
    resolved: bool
  }
)

(define-map venue-certifications
  { venue-id: uint }
  {
    certified-capacity: uint,
    wind-rating: uint,
    certification-date: uint,
    expires: uint,
    certifying-authority: principal
  }
)

;; private functions
(define-private (is-authorized-inspector (inspector principal))
  (default-to false 
    (get is-authorized (map-get? safety-inspectors { inspector: inspector })))
)

(define-private (calculate-alert-level (wind-speed uint))
  (if (>= wind-speed CRITICAL_WIND_SPEED)
    "CRITICAL"
    (if (>= wind-speed HIGH_WIND_ALERT)
      "HIGH"
      (if (>= wind-speed u2500) ;; 25 mph
        "MODERATE"
        "LOW"
      )
    )
  )
)

(define-private (is-venue-operator (venue-id uint) (caller principal))
  (match (map-get? venues { venue-id: venue-id })
    venue-data (is-eq (get operator venue-data) caller)
    false
  )
)

(define-private (requires-evacuation (wind-speed uint) (venue-capacity uint))
  (or 
    (>= wind-speed CRITICAL_WIND_SPEED)
    (and (>= wind-speed u6000) (> venue-capacity u10000)) ;; 60 mph + large capacity
  )
)

;; public functions
(define-public (register-venue 
  (name (string-ascii 100))
  (location (string-ascii 100))
  (max-capacity uint)
  (wind-threshold uint)
  (structure-type (string-ascii 50))
  )
  (let 
    ((venue-id (var-get next-venue-id)))
    (asserts! (>= wind-threshold MIN_WIND_THRESHOLD) ERR_INVALID_THRESHOLD)
    (asserts! (<= wind-threshold MAX_WIND_THRESHOLD) ERR_INVALID_THRESHOLD)
    (asserts! (> max-capacity u0) ERR_INVALID_THRESHOLD)
    
    (map-set venues
      { venue-id: venue-id }
      {
        operator: tx-sender,
        name: name,
        location: location,
        max-capacity: max-capacity,
        wind-threshold: wind-threshold,
        structure-type: structure-type,
        is-active: true,
        emergency-triggered: false,
        last-inspection: stacks-block-height
      }
    )
    
    (var-set next-venue-id (+ venue-id u1))
    (var-set total-venues (+ (var-get total-venues) u1))
    (ok venue-id)
  )
)

(define-public (record-wind-measurement 
  (venue-id uint)
  (wind-speed uint)
  (wind-gust uint)
  (wind-direction uint)
  (timestamp uint)
  )
  (let 
    (
      (venue-data (unwrap! (map-get? venues { venue-id: venue-id }) ERR_VENUE_NOT_FOUND))
      (alert-level (calculate-alert-level wind-speed))
      (inspector-data (map-get? safety-inspectors { inspector: tx-sender }))
    )
    (asserts! (is-authorized-inspector tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active venue-data) ERR_VENUE_NOT_ACTIVE)
    (asserts! (<= wind-speed MAX_WIND_THRESHOLD) ERR_INVALID_WIND_SPEED)
    (asserts! (<= wind-direction u360) ERR_INVALID_WIND_SPEED)
    
    ;; Record wind measurement
    (map-set wind-measurements
      { venue-id: venue-id, timestamp: timestamp }
      {
        wind-speed: wind-speed,
        wind-gust: wind-gust,
        wind-direction: wind-direction,
        reporter: tx-sender,
        alert-level: alert-level
      }
    )
    
    ;; Update inspector stats
    (map-set safety-inspectors
      { inspector: tx-sender }
      (merge (default-to { is-authorized: false, inspections-count: u0, specialty: "" } inspector-data) {
        inspections-count: (+ (default-to u0 (get inspections-count inspector-data)) u1)
      })
    )
    
    ;; Check if emergency action required
    (if (>= wind-speed (get wind-threshold venue-data))
      (begin
        (try! (trigger-safety-alert venue-id wind-speed timestamp))
        (if (requires-evacuation wind-speed (get max-capacity venue-data))
          (begin
            (try! (trigger-emergency-evacuation venue-id wind-speed timestamp))
            (ok { measurement-recorded: true, alert-triggered: true, evacuation-ordered: true, level: alert-level })
          )
          (ok { measurement-recorded: true, alert-triggered: true, evacuation-ordered: false, level: alert-level })
        )
      )
      (ok { measurement-recorded: true, alert-triggered: false, evacuation-ordered: false, level: alert-level })
    )
  )
)

(define-public (trigger-safety-alert (venue-id uint) (wind-speed uint) (timestamp uint))
  (let 
    (
      (venue-data (unwrap! (map-get? venues { venue-id: venue-id }) ERR_VENUE_NOT_FOUND))
    )
    (asserts! (is-authorized-inspector tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active venue-data) ERR_VENUE_NOT_ACTIVE)
    
    (map-set emergency-alerts
      { venue-id: venue-id, alert-timestamp: timestamp }
      {
        alert-type: "WIND_SAFETY_ALERT",
        wind-speed: wind-speed,
        affected-capacity: (get max-capacity venue-data),
        action-required: "Monitor conditions closely, prepare for evacuation",
        resolved: false
      }
    )
    
    (var-set total-alerts (+ (var-get total-alerts) u1))
    (ok true)
  )
)

(define-public (trigger-emergency-evacuation (venue-id uint) (wind-speed uint) (timestamp uint))
  (let 
    (
      (venue-data (unwrap! (map-get? venues { venue-id: venue-id }) ERR_VENUE_NOT_FOUND))
    )
    (asserts! (is-authorized-inspector tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active venue-data) ERR_VENUE_NOT_ACTIVE)
    (asserts! (requires-evacuation wind-speed (get max-capacity venue-data)) ERR_INVALID_WIND_SPEED)
    
    ;; Trigger emergency evacuation alert
    (map-set emergency-alerts
      { venue-id: venue-id, alert-timestamp: timestamp }
      {
        alert-type: "EMERGENCY_EVACUATION",
        wind-speed: wind-speed,
        affected-capacity: (get max-capacity venue-data),
        action-required: "IMMEDIATE EVACUATION - DANGEROUS WIND CONDITIONS",
        resolved: false
      }
    )
    
    ;; Mark venue as emergency triggered
    (map-set venues
      { venue-id: venue-id }
      (merge venue-data { emergency-triggered: true })
    )
    
    (var-set total-evacuations (+ (var-get total-evacuations) u1))
    (ok true)
  )
)

(define-public (resolve-emergency-alert (venue-id uint) (alert-timestamp uint))
  (let 
    (
      (venue-data (unwrap! (map-get? venues { venue-id: venue-id }) ERR_VENUE_NOT_FOUND))
      (alert-data (unwrap! (map-get? emergency-alerts { venue-id: venue-id, alert-timestamp: alert-timestamp }) ERR_VENUE_NOT_FOUND))
    )
    (asserts! (or (is-venue-operator venue-id tx-sender) (is-authorized-inspector tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (not (get resolved alert-data)) ERR_ALREADY_TRIGGERED)
    
    (map-set emergency-alerts
      { venue-id: venue-id, alert-timestamp: alert-timestamp }
      (merge alert-data { resolved: true })
    )
    
    ;; Reset emergency status if it was an evacuation
    (if (is-eq (get alert-type alert-data) "EMERGENCY_EVACUATION")
      (map-set venues
        { venue-id: venue-id }
        (merge venue-data { emergency-triggered: false })
      )
      true
    )
    
    (ok true)
  )
)

(define-public (certify-venue-structure 
  (venue-id uint)
  (certified-capacity uint)
  (wind-rating uint)
  (expires uint)
  )
  (let 
    (
      (venue-data (unwrap! (map-get? venues { venue-id: venue-id }) ERR_VENUE_NOT_FOUND))
    )
    (asserts! (is-authorized-inspector tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= certified-capacity (get max-capacity venue-data)) ERR_INVALID_THRESHOLD)
    (asserts! (> expires stacks-block-height) ERR_INVALID_THRESHOLD)
    
    (map-set venue-certifications
      { venue-id: venue-id }
      {
        certified-capacity: certified-capacity,
        wind-rating: wind-rating,
        certification-date: stacks-block-height,
        expires: expires,
        certifying-authority: tx-sender
      }
    )
    
    ;; Update venue inspection date
    (map-set venues
      { venue-id: venue-id }
      (merge venue-data { last-inspection: stacks-block-height })
    )
    
    (ok true)
  )
)

(define-public (authorize-safety-inspector (inspector principal) (specialty (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set safety-inspectors
      { inspector: inspector }
      { is-authorized: true, inspections-count: u0, specialty: specialty }
    )
    (ok true)
  )
)

(define-public (deactivate-venue (venue-id uint))
  (let 
    (
      (venue-data (unwrap! (map-get? venues { venue-id: venue-id }) ERR_VENUE_NOT_FOUND))
    )
    (asserts! (is-venue-operator venue-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active venue-data) ERR_VENUE_NOT_ACTIVE)
    
    (map-set venues
      { venue-id: venue-id }
      (merge venue-data { is-active: false })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-venue-info (venue-id uint))
  (map-get? venues { venue-id: venue-id })
)

(define-read-only (get-wind-measurement (venue-id uint) (timestamp uint))
  (map-get? wind-measurements { venue-id: venue-id, timestamp: timestamp })
)

(define-read-only (get-emergency-alert (venue-id uint) (alert-timestamp uint))
  (map-get? emergency-alerts { venue-id: venue-id, alert-timestamp: alert-timestamp })
)

(define-read-only (get-venue-certification (venue-id uint))
  (map-get? venue-certifications { venue-id: venue-id })
)

(define-read-only (get-inspector-info (inspector principal))
  (map-get? safety-inspectors { inspector: inspector })
)

(define-read-only (get-contract-stats)
  {
    total-venues: (var-get total-venues),
    total-alerts: (var-get total-alerts),
    total-evacuations: (var-get total-evacuations),
    next-venue-id: (var-get next-venue-id)
  }
)

(define-read-only (is-inspector-authorized (inspector principal))
  (is-authorized-inspector inspector)
)

(define-read-only (check-evacuation-required (wind-speed uint) (capacity uint))
  (requires-evacuation wind-speed capacity)
)

