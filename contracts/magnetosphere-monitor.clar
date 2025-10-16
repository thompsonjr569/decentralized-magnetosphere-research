;; Magnetosphere Monitor Smart Contract
;; Monitor Earth's magnetosphere and space weather conditions

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_READING (err u101))
(define-constant ERR_STATION_EXISTS (err u102))
(define-constant ERR_STATION_NOT_FOUND (err u103))
(define-constant ERR_INVALID_STORM_LEVEL (err u104))

;; Data Variables
(define-data-var next-station-id uint u1)
(define-data-var next-reading-id uint u1)
(define-data-var global-alert-level uint u0)
(define-data-var total-stations uint u0)
(define-data-var active-storm-count uint u0)

;; Data Maps
(define-map monitoring-stations uint {
    operator: principal,
    location: (string-ascii 50),
    latitude: int,
    longitude: int,
    status: (string-ascii 20),
    last-reading-time: uint,
    is-active: bool
})

(define-map magnetosphere-readings uint {
    station-id: uint,
    timestamp: uint,
    magnetic-field-strength: uint,
    solar-wind-speed: uint,
    proton-density: uint,
    kp-index: uint,
    dst-index: int,
    reading-quality: uint
})

(define-map solar-storms uint {
    storm-id: uint,
    start-time: uint,
    end-time: (optional uint),
    intensity-level: uint,
    source-region: (string-ascii 30),
    predicted-impact: uint,
    affected-satellites: uint,
    status: (string-ascii 20)
})

(define-map station-operators principal {
    station-count: uint,
    registration-time: uint,
    total-readings: uint,
    reliability-score: uint,
    is-verified: bool
})

(define-map geomagnetic-alerts uint {
    alert-id: uint,
    alert-level: uint,
    issued-time: uint,
    expires-time: uint,
    affected-regions: (string-ascii 100),
    alert-message: (string-ascii 200),
    is-active: bool
})

;; Public Functions

;; Register new monitoring station
(define-public (register-station (location (string-ascii 50)) (latitude int) (longitude int))
    (let ((station-id (var-get next-station-id)))
        (asserts! (is-none (map-get? monitoring-stations station-id)) ERR_STATION_EXISTS)
        (map-set monitoring-stations station-id {
            operator: tx-sender,
            location: location,
            latitude: latitude,
            longitude: longitude,
            status: "active",
            last-reading-time: stacks-block-height,
            is-active: true
        })
        (map-set station-operators tx-sender {
            station-count: (+ (get station-count (default-to {station-count: u0, registration-time: stacks-block-height, total-readings: u0, reliability-score: u100, is-verified: false} (map-get? station-operators tx-sender))) u1),
            registration-time: (get registration-time (default-to {station-count: u0, registration-time: stacks-block-height, total-readings: u0, reliability-score: u100, is-verified: false} (map-get? station-operators tx-sender))),
            total-readings: (get total-readings (default-to {station-count: u0, registration-time: stacks-block-height, total-readings: u0, reliability-score: u100, is-verified: false} (map-get? station-operators tx-sender))),
            reliability-score: (get reliability-score (default-to {station-count: u0, registration-time: stacks-block-height, total-readings: u0, reliability-score: u100, is-verified: false} (map-get? station-operators tx-sender))),
            is-verified: (get is-verified (default-to {station-count: u0, registration-time: stacks-block-height, total-readings: u0, reliability-score: u100, is-verified: false} (map-get? station-operators tx-sender)))
        })
        (var-set next-station-id (+ station-id u1))
        (var-set total-stations (+ (var-get total-stations) u1))
        (ok station-id)
    )
)

;; Submit magnetosphere reading
(define-public (submit-reading (station-id uint) (magnetic-field-strength uint) (solar-wind-speed uint) (proton-density uint) (kp-index uint) (dst-index int))
    (let ((station (unwrap! (map-get? monitoring-stations station-id) ERR_STATION_NOT_FOUND))
          (reading-id (var-get next-reading-id)))
        (asserts! (is-eq (get operator station) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (get is-active station) ERR_UNAUTHORIZED)
        (asserts! (and (<= kp-index u9) (<= magnetic-field-strength u1000) (<= solar-wind-speed u2000)) ERR_INVALID_READING)
        
        (map-set magnetosphere-readings reading-id {
            station-id: station-id,
            timestamp: stacks-block-height,
            magnetic-field-strength: magnetic-field-strength,
            solar-wind-speed: solar-wind-speed,
            proton-density: proton-density,
            kp-index: kp-index,
            dst-index: dst-index,
            reading-quality: (calculate-reading-quality magnetic-field-strength solar-wind-speed kp-index)
        })
        
        (map-set monitoring-stations station-id (merge station {last-reading-time: stacks-block-height}))
        
        ;; Update operator statistics
        (let ((operator-data (unwrap! (map-get? station-operators tx-sender) ERR_UNAUTHORIZED)))
            (map-set station-operators tx-sender (merge operator-data {
                total-readings: (+ (get total-readings operator-data) u1)
            }))
        )
        
        (var-set next-reading-id (+ reading-id u1))
        
        ;; Check for storm conditions
        (if (>= kp-index u6)
            (unwrap! (detect-solar-storm kp-index magnetic-field-strength dst-index) ERR_INVALID_READING)
            true
        )
        
        (ok reading-id)
    )
)

;; Report solar storm
(define-public (report-storm (intensity-level uint) (source-region (string-ascii 30)) (predicted-impact uint))
    (let ((storm-id (var-get next-reading-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (>= intensity-level u1) (<= intensity-level u5)) ERR_INVALID_STORM_LEVEL)
        
        (map-set solar-storms storm-id {
            storm-id: storm-id,
            start-time: stacks-block-height,
            end-time: none,
            intensity-level: intensity-level,
            source-region: source-region,
            predicted-impact: predicted-impact,
            affected-satellites: u0,
            status: "active"
        })
        
        (var-set active-storm-count (+ (var-get active-storm-count) u1))
        (var-set global-alert-level (if (> intensity-level (var-get global-alert-level)) intensity-level (var-get global-alert-level)))
        
        (ok storm-id)
    )
)

;; Issue geomagnetic alert
(define-public (issue-alert (alert-level uint) (duration uint) (affected-regions (string-ascii 100)) (message (string-ascii 200)))
    (let ((alert-id (var-get next-reading-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (>= alert-level u1) (<= alert-level u5)) ERR_INVALID_STORM_LEVEL)
        
        (map-set geomagnetic-alerts alert-id {
            alert-id: alert-id,
            alert-level: alert-level,
            issued-time: stacks-block-height,
            expires-time: (+ stacks-block-height duration),
            affected-regions: affected-regions,
            alert-message: message,
            is-active: true
        })
        
        (ok alert-id)
    )
)

;; Private Functions

;; Calculate reading quality score
(define-private (calculate-reading-quality (magnetic-field uint) (solar-wind uint) (kp uint))
    (let ((base-quality u100))
        (if (and (<= magnetic-field u500) (<= solar-wind u800) (<= kp u5))
            base-quality
            (if (and (<= magnetic-field u800) (<= solar-wind u1200) (<= kp u7))
                u80
                u60
            )
        )
    )
)

;; Detect potential solar storm conditions
(define-private (detect-solar-storm (kp-index uint) (magnetic-field uint) (dst-index int))
    (if (or (>= kp-index u7) (and (>= magnetic-field u600) (< dst-index -50)))
        (begin
            (var-set global-alert-level (if (>= kp-index u8) u4 u3))
            (ok true)
        )
        (ok false)
    )
)

;; Read-only Functions

;; Get station information
(define-read-only (get-station (station-id uint))
    (map-get? monitoring-stations station-id)
)

;; Get latest reading for station
(define-read-only (get-station-reading (station-id uint))
    (map-get? magnetosphere-readings station-id)
)

;; Get global alert level
(define-read-only (get-global-alert-level)
    (var-get global-alert-level)
)

;; Get active storm count
(define-read-only (get-active-storm-count)
    (var-get active-storm-count)
)

;; Get total stations
(define-read-only (get-total-stations)
    (var-get total-stations)
)

;; Get operator statistics
(define-read-only (get-operator-stats (operator principal))
    (map-get? station-operators operator)
)

;; Get storm information
(define-read-only (get-storm-info (storm-id uint))
    (map-get? solar-storms storm-id)
)

;; Get alert information
(define-read-only (get-alert-info (alert-id uint))
    (map-get? geomagnetic-alerts alert-id)
)

;; Check if conditions are stable
(define-read-only (is-magnetosphere-stable)
    (and (<= (var-get global-alert-level) u2) (<= (var-get active-storm-count) u1))
)

;; title: magnetosphere-monitor
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

