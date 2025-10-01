;; title: temperature-extreme-detector
;; version: 1.0.0
;; summary: Dangerous heat or cold condition detection for attendee safety
;; description: Monitors temperature extremes and manages temperature-based event safety protocols

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_INVALID_THRESHOLD (err u301))
(define-constant ERR_LOCATION_NOT_FOUND (err u302))
(define-constant ERR_ALREADY_TRIGGERED (err u303))
(define-constant ERR_INVALID_TEMPERATURE (err u304))
(define-constant ERR_LOCATION_NOT_ACTIVE (err u305))
(define-constant MAX_TEMP_THRESHOLD 15000)  ;; 150.0F in tenths
(define-constant MIN_TEMP_THRESHOLD -40000) ;; -40.0F in tenths
(define-constant EXTREME_HEAT_THRESHOLD 10500) ;; 105.0F - dangerous heat
(define-constant EXTREME_COLD_THRESHOLD 100)   ;; 10.0F - dangerous cold
(define-constant HEAT_INDEX_DANGER 10800)      ;; 108.0F heat index - extreme danger
(define-constant WIND_CHILL_DANGER -100)       ;; -10.0F wind chill - extreme danger

;; data vars
(define-data-var next-location-id uint u1)
(define-data-var total-locations uint u0)
(define-data-var total-heat-alerts uint u0)
(define-data-var total-cold-alerts uint u0)
(define-data-var total-event-cancellations uint u0)

;; data maps
(define-map monitoring-locations
  { location-id: uint }
  {
    manager: principal,
    name: (string-ascii 100),
    geographic-location: (string-ascii 100),
    event-capacity: uint,
    heat-threshold: int,    ;; in tenths of degrees F
    cold-threshold: int,    ;; in tenths of degrees F
    is-active: bool,
    emergency-triggered: bool,
    last-reading: uint
  }
)

(define-map temperature-readings
  { location-id: uint, timestamp: uint }
  {
    temperature: int,      ;; in tenths of degrees F
    humidity: uint,        ;; percentage 0-100
    heat-index: int,       ;; calculated heat index in tenths of degrees F
    wind-chill: int,       ;; calculated wind chill in tenths of degrees F
    wind-speed: uint,      ;; in tenths of mph for calculations
    reporter: principal,
    alert-level: (string-ascii 20)
  }
)

(define-map temperature-monitors
  { monitor: principal }
  { is-authorized: bool, readings-count: uint, specialization: (string-ascii 50) }
)

(define-map temperature-alerts
  { location-id: uint, alert-timestamp: uint }
  {
    alert-type: (string-ascii 30),
    temperature: int,
    calculated-index: int,  ;; heat index or wind chill
    affected-capacity: uint,
    safety-action: (string-ascii 150),
    resolved: bool
  }
)

(define-map safety-protocols
  { location-id: uint }
  {
    cooling-stations: uint,
    warming-stations: uint,
    medical-staff: uint,
    evacuation-plan: (string-ascii 200),
    emergency-contacts: (string-ascii 100)
  }
)

;; private functions
(define-private (is-authorized-monitor (monitor principal))
  (default-to false 
    (get is-authorized (map-get? temperature-monitors { monitor: monitor })))
)

(define-private (calculate-heat-index (temp int) (humidity uint))
  ;; Simplified heat index calculation for temperatures in tenths
  ;; Formula approximation: HI = T + 0.5 * (humidity - 40)
  (if (< temp 800) ;; Below 80F, heat index = temperature
    temp
    (+ temp (/ (* (- (to-int humidity) 40) 5) 10))
  )
)

(define-private (calculate-wind-chill (temp int) (wind-speed uint))
  ;; Simplified wind chill calculation for temperatures in tenths
  ;; Formula approximation: WC = T - (wind_speed / 4)
  (if (> temp 500) ;; Above 50F, wind chill = temperature
    temp
    (- temp (to-int (/ wind-speed u4)))
  )
)

(define-private (determine-alert-level (temp int) (heat-index int) (wind-chill int))
  (if (or (>= heat-index HEAT_INDEX_DANGER) (<= wind-chill WIND_CHILL_DANGER))
    "EXTREME"
    (if (or (>= temp EXTREME_HEAT_THRESHOLD) (<= temp EXTREME_COLD_THRESHOLD))
      "HIGH"
      (if (or (>= temp 950) (<= temp 320)) ;; 95F or 32F
        "MODERATE"
        "LOW"
      )
    )
  )
)

(define-private (is-location-manager (location-id uint) (caller principal))
  (match (map-get? monitoring-locations { location-id: location-id })
    location-data (is-eq (get manager location-data) caller)
    false
  )
)

(define-private (requires-event-cancellation (temp int) (heat-index int) (wind-chill int) (capacity uint))
  (or 
    (>= heat-index HEAT_INDEX_DANGER)
    (<= wind-chill WIND_CHILL_DANGER)
    (and (>= temp 1100) (> capacity u5000)) ;; 110F + large crowd
    (and (<= temp 0) (> capacity u1000))     ;; Below 0F + any significant crowd
  )
)

;; public functions
(define-public (register-monitoring-location 
  (name (string-ascii 100))
  (geographic-location (string-ascii 100))
  (event-capacity uint)
  (heat-threshold int)
  (cold-threshold int)
  )
  (let 
    ((location-id (var-get next-location-id)))
    (asserts! (>= heat-threshold MIN_TEMP_THRESHOLD) ERR_INVALID_THRESHOLD)
    (asserts! (<= heat-threshold MAX_TEMP_THRESHOLD) ERR_INVALID_THRESHOLD)
    (asserts! (>= cold-threshold MIN_TEMP_THRESHOLD) ERR_INVALID_THRESHOLD)
    (asserts! (<= cold-threshold MAX_TEMP_THRESHOLD) ERR_INVALID_THRESHOLD)
    (asserts! (> event-capacity u0) ERR_INVALID_THRESHOLD)
    (asserts! (> heat-threshold cold-threshold) ERR_INVALID_THRESHOLD)
    
    (map-set monitoring-locations
      { location-id: location-id }
      {
        manager: tx-sender,
        name: name,
        geographic-location: geographic-location,
        event-capacity: event-capacity,
        heat-threshold: heat-threshold,
        cold-threshold: cold-threshold,
        is-active: true,
        emergency-triggered: false,
        last-reading: stacks-block-height
      }
    )
    
    (var-set next-location-id (+ location-id u1))
    (var-set total-locations (+ (var-get total-locations) u1))
    (ok location-id)
  )
)

(define-public (record-temperature-reading 
  (location-id uint)
  (temperature int)
  (humidity uint)
  (wind-speed uint)
  (timestamp uint)
  )
  (let 
    (
      (location-data (unwrap! (map-get? monitoring-locations { location-id: location-id }) ERR_LOCATION_NOT_FOUND))
      (heat-index (calculate-heat-index temperature humidity))
      (wind-chill (calculate-wind-chill temperature wind-speed))
      (alert-level (determine-alert-level temperature heat-index wind-chill))
      (monitor-data (map-get? temperature-monitors { monitor: tx-sender }))
    )
    (asserts! (is-authorized-monitor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active location-data) ERR_LOCATION_NOT_ACTIVE)
    (asserts! (>= temperature MIN_TEMP_THRESHOLD) ERR_INVALID_TEMPERATURE)
    (asserts! (<= temperature MAX_TEMP_THRESHOLD) ERR_INVALID_TEMPERATURE)
    (asserts! (<= humidity u100) ERR_INVALID_TEMPERATURE)
    
    ;; Record temperature reading
    (map-set temperature-readings
      { location-id: location-id, timestamp: timestamp }
      {
        temperature: temperature,
        humidity: humidity,
        heat-index: heat-index,
        wind-chill: wind-chill,
        wind-speed: wind-speed,
        reporter: tx-sender,
        alert-level: alert-level
      }
    )
    
    ;; Update monitor stats
    (map-set temperature-monitors
      { monitor: tx-sender }
      (merge (default-to { is-authorized: false, readings-count: u0, specialization: "" } monitor-data) {
        readings-count: (+ (default-to u0 (get readings-count monitor-data)) u1)
      })
    )
    
    ;; Update location last reading
    (map-set monitoring-locations
      { location-id: location-id }
      (merge location-data { last-reading: timestamp })
    )
    
    ;; Check for temperature alerts
    (let 
      (
        (heat-alert-needed (>= temperature (get heat-threshold location-data)))
        (cold-alert-needed (<= temperature (get cold-threshold location-data)))
        (extreme-conditions (requires-event-cancellation temperature heat-index wind-chill (get event-capacity location-data)))
      )
      (if (or heat-alert-needed cold-alert-needed)
        (begin
          (if heat-alert-needed
            (try! (trigger-heat-alert location-id temperature heat-index timestamp))
            (try! (trigger-cold-alert location-id temperature wind-chill timestamp))
          )
          (if extreme-conditions
            (begin
              (try! (trigger-event-cancellation location-id temperature heat-index wind-chill timestamp))
              (ok { reading-recorded: true, alert-triggered: true, cancellation-ordered: true, level: alert-level })
            )
            (ok { reading-recorded: true, alert-triggered: true, cancellation-ordered: false, level: alert-level })
          )
        )
        (ok { reading-recorded: true, alert-triggered: false, cancellation-ordered: false, level: alert-level })
      )
    )
  )
)

(define-public (trigger-heat-alert (location-id uint) (temperature int) (heat-index int) (timestamp uint))
  (let 
    (
      (location-data (unwrap! (map-get? monitoring-locations { location-id: location-id }) ERR_LOCATION_NOT_FOUND))
    )
    (asserts! (is-authorized-monitor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active location-data) ERR_LOCATION_NOT_ACTIVE)
    
    (map-set temperature-alerts
      { location-id: location-id, alert-timestamp: timestamp }
      {
        alert-type: "HEAT_WARNING",
        temperature: temperature,
        calculated-index: heat-index,
        affected-capacity: (get event-capacity location-data),
        safety-action: "Activate cooling stations, increase hydration stations, monitor attendees for heat-related illness",
        resolved: false
      }
    )
    
    (var-set total-heat-alerts (+ (var-get total-heat-alerts) u1))
    (ok true)
  )
)

(define-public (trigger-cold-alert (location-id uint) (temperature int) (wind-chill int) (timestamp uint))
  (let 
    (
      (location-data (unwrap! (map-get? monitoring-locations { location-id: location-id }) ERR_LOCATION_NOT_FOUND))
    )
    (asserts! (is-authorized-monitor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active location-data) ERR_LOCATION_NOT_ACTIVE)
    
    (map-set temperature-alerts
      { location-id: location-id, alert-timestamp: timestamp }
      {
        alert-type: "COLD_WARNING",
        temperature: temperature,
        calculated-index: wind-chill,
        affected-capacity: (get event-capacity location-data),
        safety-action: "Activate warming stations, ensure proper shelter, monitor for hypothermia and frostbite",
        resolved: false
      }
    )
    
    (var-set total-cold-alerts (+ (var-get total-cold-alerts) u1))
    (ok true)
  )
)

(define-public (trigger-event-cancellation 
  (location-id uint)
  (temperature int)
  (heat-index int)
  (wind-chill int)
  (timestamp uint)
  )
  (let 
    (
      (location-data (unwrap! (map-get? monitoring-locations { location-id: location-id }) ERR_LOCATION_NOT_FOUND))
    )
    (asserts! (is-authorized-monitor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active location-data) ERR_LOCATION_NOT_ACTIVE)
    (asserts! (requires-event-cancellation temperature heat-index wind-chill (get event-capacity location-data)) ERR_INVALID_TEMPERATURE)
    
    (map-set temperature-alerts
      { location-id: location-id, alert-timestamp: timestamp }
      {
        alert-type: "EVENT_CANCELLATION",
        temperature: temperature,
        calculated-index: (if (>= heat-index HEAT_INDEX_DANGER) heat-index wind-chill),
        affected-capacity: (get event-capacity location-data),
        safety-action: "IMMEDIATE EVENT CANCELLATION - EXTREME TEMPERATURE CONDITIONS POSE SEVERE HEALTH RISK",
        resolved: false
      }
    )
    
    ;; Mark location as emergency triggered
    (map-set monitoring-locations
      { location-id: location-id }
      (merge location-data { emergency-triggered: true })
    )
    
    (var-set total-event-cancellations (+ (var-get total-event-cancellations) u1))
    (ok true)
  )
)

(define-public (setup-safety-protocols 
  (location-id uint)
  (cooling-stations uint)
  (warming-stations uint)
  (medical-staff uint)
  (evacuation-plan (string-ascii 200))
  (emergency-contacts (string-ascii 100))
  )
  (let 
    (
      (location-data (unwrap! (map-get? monitoring-locations { location-id: location-id }) ERR_LOCATION_NOT_FOUND))
    )
    (asserts! (is-location-manager location-id tx-sender) ERR_UNAUTHORIZED)
    
    (map-set safety-protocols
      { location-id: location-id }
      {
        cooling-stations: cooling-stations,
        warming-stations: warming-stations,
        medical-staff: medical-staff,
        evacuation-plan: evacuation-plan,
        emergency-contacts: emergency-contacts
      }
    )
    (ok true)
  )
)

(define-public (resolve-temperature-alert (location-id uint) (alert-timestamp uint))
  (let 
    (
      (location-data (unwrap! (map-get? monitoring-locations { location-id: location-id }) ERR_LOCATION_NOT_FOUND))
      (alert-data (unwrap! (map-get? temperature-alerts { location-id: location-id, alert-timestamp: alert-timestamp }) ERR_LOCATION_NOT_FOUND))
    )
    (asserts! (or (is-location-manager location-id tx-sender) (is-authorized-monitor tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (not (get resolved alert-data)) ERR_ALREADY_TRIGGERED)
    
    (map-set temperature-alerts
      { location-id: location-id, alert-timestamp: alert-timestamp }
      (merge alert-data { resolved: true })
    )
    
    ;; Reset emergency status if it was a cancellation
    (if (is-eq (get alert-type alert-data) "EVENT_CANCELLATION")
      (map-set monitoring-locations
        { location-id: location-id }
        (merge location-data { emergency-triggered: false })
      )
      true
    )
    
    (ok true)
  )
)

(define-public (authorize-temperature-monitor (monitor principal) (specialization (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set temperature-monitors
      { monitor: monitor }
      { is-authorized: true, readings-count: u0, specialization: specialization }
    )
    (ok true)
  )
)

(define-public (deactivate-location (location-id uint))
  (let 
    (
      (location-data (unwrap! (map-get? monitoring-locations { location-id: location-id }) ERR_LOCATION_NOT_FOUND))
    )
    (asserts! (is-location-manager location-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active location-data) ERR_LOCATION_NOT_ACTIVE)
    
    (map-set monitoring-locations
      { location-id: location-id }
      (merge location-data { is-active: false })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-location-info (location-id uint))
  (map-get? monitoring-locations { location-id: location-id })
)

(define-read-only (get-temperature-reading (location-id uint) (timestamp uint))
  (map-get? temperature-readings { location-id: location-id, timestamp: timestamp })
)

(define-read-only (get-temperature-alert (location-id uint) (alert-timestamp uint))
  (map-get? temperature-alerts { location-id: location-id, alert-timestamp: alert-timestamp })
)

(define-read-only (get-safety-protocols (location-id uint))
  (map-get? safety-protocols { location-id: location-id })
)

(define-read-only (get-monitor-info (monitor principal))
  (map-get? temperature-monitors { monitor: monitor })
)

(define-read-only (get-contract-stats)
  {
    total-locations: (var-get total-locations),
    total-heat-alerts: (var-get total-heat-alerts),
    total-cold-alerts: (var-get total-cold-alerts),
    total-event-cancellations: (var-get total-event-cancellations),
    next-location-id: (var-get next-location-id)
  }
)

(define-read-only (is-monitor-authorized (monitor principal))
  (is-authorized-monitor monitor)
)

(define-read-only (calculate-heat-index-public (temp int) (humidity uint))
  (calculate-heat-index temp humidity)
)

(define-read-only (calculate-wind-chill-public (temp int) (wind-speed uint))
  (calculate-wind-chill temp wind-speed)
)

(define-read-only (check-cancellation-required (temp int) (heat-index int) (wind-chill int) (capacity uint))
  (requires-event-cancellation temp heat-index wind-chill capacity)
)

