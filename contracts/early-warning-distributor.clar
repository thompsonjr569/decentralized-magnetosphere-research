;; Early Warning Distributor Smart Contract
;; Distribute space weather early warnings and manage protection protocols

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_ALERT (err u201))
(define-constant ERR_SUBSCRIBER_EXISTS (err u202))
(define-constant ERR_SUBSCRIBER_NOT_FOUND (err u203))
(define-constant ERR_INVALID_PRIORITY (err u204))
(define-constant ERR_INSUFFICIENT_BALANCE (err u205))

;; Data Variables
(define-data-var next-warning-id uint u1)
(define-data-var next-subscriber-id uint u1)
(define-data-var total-warnings-sent uint u0)
(define-data-var total-subscribers uint u0)
(define-data-var warning-fee uint u1000)
(define-data-var prediction-accuracy uint u85)

;; Data Maps
(define-map warning-subscribers principal {
    subscriber-id: uint,
    organization: (string-ascii 100),
    subscription-type: (string-ascii 30),
    priority-level: uint,
    contact-method: (string-ascii 50),
    registration-time: uint,
    warnings-received: uint,
    is-active: bool,
    balance: uint
})

(define-map space-weather-warnings uint {
    warning-id: uint,
    alert-level: uint,
    warning-type: (string-ascii 50),
    issued-time: uint,
    valid-until: uint,
    affected-regions: (string-ascii 150),
    impact-probability: uint,
    protection-measures: (string-ascii 200),
    subscribers-notified: uint,
    issuer: principal
})

(define-map protection-protocols uint {
    protocol-id: uint,
    protocol-name: (string-ascii 80),
    alert-threshold: uint,
    activation-time: uint,
    duration: uint,
    affected-systems: (string-ascii 100),
    success-rate: uint,
    cost: uint,
    is-active: bool
})

(define-map satellite-operators principal {
    operator-name: (string-ascii 80),
    satellite-count: uint,
    protection-level: uint,
    response-time: uint,
    last-alert-response: uint,
    total-protected: uint,
    damage-prevented: uint
})

(define-map warning-effectiveness uint {
    warning-id: uint,
    predicted-impact: uint,
    actual-impact: uint,
    accuracy-score: uint,
    damage-prevented: uint,
    cost-savings: uint,
    feedback-score: uint
})

(define-map impact-assessments uint {
    assessment-id: uint,
    warning-id: uint,
    assessment-time: uint,
    predicted-damage: uint,
    actual-damage: uint,
    satellites-affected: uint,
    recovery-time: uint,
    economic-impact: uint
})

;; Public Functions

;; Subscribe to early warning system
(define-public (subscribe-to-warnings (organization (string-ascii 100)) (subscription-type (string-ascii 30)) (priority-level uint) (contact-method (string-ascii 50)))
    (let ((subscriber-id (var-get next-subscriber-id)))
        (asserts! (is-none (map-get? warning-subscribers tx-sender)) ERR_SUBSCRIBER_EXISTS)
        (asserts! (and (>= priority-level u1) (<= priority-level u5)) ERR_INVALID_PRIORITY)
        
        (map-set warning-subscribers tx-sender {
            subscriber-id: subscriber-id,
            organization: organization,
            subscription-type: subscription-type,
            priority-level: priority-level,
            contact-method: contact-method,
            registration-time: stacks-block-height,
            warnings-received: u0,
            is-active: true,
            balance: u0
        })
        
        (var-set next-subscriber-id (+ subscriber-id u1))
        (var-set total-subscribers (+ (var-get total-subscribers) u1))
        
        (ok subscriber-id)
    )
)

;; Issue space weather warning
(define-public (issue-warning (alert-level uint) (warning-type (string-ascii 50)) (duration uint) (affected-regions (string-ascii 150)) (impact-probability uint) (protection-measures (string-ascii 200)))
    (let ((warning-id (var-get next-warning-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (>= alert-level u1) (<= alert-level u5)) ERR_INVALID_ALERT)
        (asserts! (<= impact-probability u100) ERR_INVALID_ALERT)
        
        (map-set space-weather-warnings warning-id {
            warning-id: warning-id,
            alert-level: alert-level,
            warning-type: warning-type,
            issued-time: stacks-block-height,
            valid-until: (+ stacks-block-height duration),
            affected-regions: affected-regions,
            impact-probability: impact-probability,
            protection-measures: protection-measures,
            subscribers-notified: u0,
            issuer: tx-sender
        })
        
        (var-set next-warning-id (+ warning-id u1))
        (var-set total-warnings-sent (+ (var-get total-warnings-sent) u1))
        
        ;; Automatically activate high-priority protocols
        (if (>= alert-level u4)
            (unwrap! (activate-protection-protocol alert-level) ERR_INVALID_ALERT)
            true
        )
        
        (ok warning-id)
    )
)

;; Register satellite operator
(define-public (register-satellite-operator (operator-name (string-ascii 80)) (satellite-count uint) (protection-level uint))
    (begin
        (asserts! (is-none (map-get? satellite-operators tx-sender)) ERR_SUBSCRIBER_EXISTS)
        (asserts! (and (>= protection-level u1) (<= protection-level u5)) ERR_INVALID_PRIORITY)
        
        (map-set satellite-operators tx-sender {
            operator-name: operator-name,
            satellite-count: satellite-count,
            protection-level: protection-level,
            response-time: u0,
            last-alert-response: u0,
            total-protected: u0,
            damage-prevented: u0
        })
        
        (ok true)
    )
)

;; Create protection protocol
(define-public (create-protection-protocol (protocol-name (string-ascii 80)) (alert-threshold uint) (duration uint) (affected-systems (string-ascii 100)) (cost uint))
    (let ((protocol-id (var-get next-warning-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (>= alert-threshold u1) (<= alert-threshold u5)) ERR_INVALID_PRIORITY)
        
        (map-set protection-protocols protocol-id {
            protocol-id: protocol-id,
            protocol-name: protocol-name,
            alert-threshold: alert-threshold,
            activation-time: u0,
            duration: duration,
            affected-systems: affected-systems,
            success-rate: u0,
            cost: cost,
            is-active: false
        })
        
        (ok protocol-id)
    )
)

;; Report warning effectiveness
(define-public (report-effectiveness (warning-id uint) (actual-impact uint) (damage-prevented uint) (cost-savings uint) (feedback-score uint))
    (let ((warning (unwrap! (map-get? space-weather-warnings warning-id) ERR_INVALID_ALERT)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= feedback-score u100) ERR_INVALID_ALERT)
        
        (let ((accuracy (calculate-prediction-accuracy (get impact-probability warning) actual-impact)))
            (map-set warning-effectiveness warning-id {
                warning-id: warning-id,
                predicted-impact: (get impact-probability warning),
                actual-impact: actual-impact,
                accuracy-score: accuracy,
                damage-prevented: damage-prevented,
                cost-savings: cost-savings,
                feedback-score: feedback-score
            })
            
            ;; Update global prediction accuracy
            (var-set prediction-accuracy (/ (+ (* (var-get prediction-accuracy) u9) accuracy) u10))
            
            (ok accuracy)
        )
    )
)

;; Top up subscriber balance
(define-public (top-up-balance (amount uint))
    (let ((subscriber (unwrap! (map-get? warning-subscribers tx-sender) ERR_SUBSCRIBER_NOT_FOUND)))
        (map-set warning-subscribers tx-sender (merge subscriber {
            balance: (+ (get balance subscriber) amount)
        }))
        (ok (+ (get balance subscriber) amount))
    )
)

;; Private Functions

;; Activate protection protocol based on alert level
(define-private (activate-protection-protocol (alert-level uint))
    (let ((protocol-cost (if (>= alert-level u5) u5000 u3000)))
        ;; Simulate protocol activation
        (ok true)
    )
)

;; Calculate prediction accuracy
(define-private (calculate-prediction-accuracy (predicted uint) (actual uint))
    (let ((difference (if (> predicted actual) (- predicted actual) (- actual predicted))))
        (if (<= difference u10)
            u95
            (if (<= difference u25)
                u80
                u60
            )
        )
    )
)

;; Calculate warning priority score
(define-private (calculate-priority-score (alert-level uint) (impact-probability uint) (subscriber-priority uint))
    (+ (* alert-level u20) (* impact-probability u5) (* subscriber-priority u10))
)

;; Validate warning parameters
(define-private (validate-warning-params (alert-level uint) (impact-probability uint) (duration uint))
    (and 
        (and (>= alert-level u1) (<= alert-level u5))
        (and (>= impact-probability u0) (<= impact-probability u100))
        (> duration u0)
    )
)

;; Read-only Functions

;; Get subscriber information
(define-read-only (get-subscriber (subscriber principal))
    (map-get? warning-subscribers subscriber)
)

;; Get warning details
(define-read-only (get-warning (warning-id uint))
    (map-get? space-weather-warnings warning-id)
)

;; Get protection protocol
(define-read-only (get-protocol (protocol-id uint))
    (map-get? protection-protocols protocol-id)
)

;; Get satellite operator info
(define-read-only (get-satellite-operator (operator principal))
    (map-get? satellite-operators operator)
)

;; Get warning effectiveness
(define-read-only (get-warning-effectiveness (warning-id uint))
    (map-get? warning-effectiveness warning-id)
)

;; Get total warnings sent
(define-read-only (get-total-warnings)
    (var-get total-warnings-sent)
)

;; Get total subscribers
(define-read-only (get-total-subscribers)
    (var-get total-subscribers)
)

;; Get current prediction accuracy
(define-read-only (get-prediction-accuracy)
    (var-get prediction-accuracy)
)

;; Get warning fee
(define-read-only (get-warning-fee)
    (var-get warning-fee)
)

;; Check if subscriber is active
(define-read-only (is-subscriber-active (subscriber principal))
    (match (map-get? warning-subscribers subscriber)
        subscriber-data (get is-active subscriber-data)
        false
    )
)

;; title: early-warning-distributor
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

