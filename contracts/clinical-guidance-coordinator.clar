;; Clinical Guidance Coordinator
;; Coordinate clinical decision support and treatment guidance, provide evidence-based recommendations,
;; manage clinical protocols, support diagnostic decisions, and improve care quality

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_DECISION (err u101))
(define-constant ERR_DECISION_EXISTS (err u102))
(define-constant ERR_DECISION_NOT_FOUND (err u103))
(define-constant ERR_INVALID_OUTCOME (err u104))
(define-constant ERR_INVALID_PROTOCOL (err u105))
(define-constant ERR_PROTOCOL_NOT_FOUND (err u106))

;; Data structures
(define-map clinical-decisions
  { decision-id: uint }
  {
    provider: principal,
    patient-hash: (buff 32),
    diagnosis-code: (string-ascii 20),
    recommendation: (string-ascii 500),
    confidence-score: uint,
    protocol-version: uint,
    timestamp: uint,
    outcome-tracked: bool,
    quality-score: uint
  }
)

(define-map clinical-protocols
  { protocol-id: uint }
  {
    name: (string-ascii 100),
    version: uint,
    description: (string-ascii 500),
    effectiveness-score: uint,
    usage-count: uint,
    last-updated: uint,
    active: bool
  }
)

(define-map decision-outcomes
  { decision-id: uint }
  {
    actual-outcome: (string-ascii 200),
    effectiveness-rating: uint,
    adherence-rate: uint,
    cost-impact: int,
    time-to-outcome: uint,
    recorded-by: principal,
    timestamp: uint
  }
)

(define-map provider-performance
  { provider: principal }
  {
    total-decisions: uint,
    successful-outcomes: uint,
    average-confidence: uint,
    quality-rating: uint,
    protocol-adherence: uint,
    last-activity: uint
  }
)

(define-map authorized-providers principal bool)

;; Data variables
(define-data-var next-decision-id uint u1)
(define-data-var next-protocol-id uint u1)
(define-data-var total-decisions uint u0)
(define-data-var total-protocols uint u0)
(define-data-var system-quality-score uint u0)
(define-data-var current-timestamp uint u0)

;; Authorization functions
(define-public (authorize-provider (provider principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set authorized-providers provider true))
  )
)

(define-public (revoke-provider (provider principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set authorized-providers provider false))
  )
)

(define-read-only (is-authorized-provider (provider principal))
  (default-to false (map-get? authorized-providers provider))
)

;; Clinical decision functions
(define-public (register-clinical-decision 
  (patient-hash (buff 32))
  (diagnosis-code (string-ascii 20))
  (recommendation (string-ascii 500))
  (confidence-score uint)
  (protocol-version uint)
)
  (let
    (
      (decision-id (var-get next-decision-id))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-provider tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= confidence-score u1) (<= confidence-score u100)) ERR_INVALID_DECISION)
    (asserts! (is-none (map-get? clinical-decisions { decision-id: decision-id })) ERR_DECISION_EXISTS)
    
    (map-set clinical-decisions 
      { decision-id: decision-id }
      {
        provider: tx-sender,
        patient-hash: patient-hash,
        diagnosis-code: diagnosis-code,
        recommendation: recommendation,
        confidence-score: confidence-score,
        protocol-version: protocol-version,
        timestamp: current-time,
        outcome-tracked: false,
        quality-score: u0
      }
    )
    
    ;; Update provider performance
    (update-provider-stats tx-sender)
    
    ;; Update counters
    (var-set next-decision-id (+ decision-id u1))
    (var-set total-decisions (+ (var-get total-decisions) u1))
    (var-set current-timestamp current-time)
    
    (ok decision-id)
  )
)

(define-public (record-decision-outcome
  (decision-id uint)
  (actual-outcome (string-ascii 200))
  (effectiveness-rating uint)
  (adherence-rate uint)
  (cost-impact int)
  (time-to-outcome uint)
)
  (let
    (
      (decision-data (unwrap! (map-get? clinical-decisions { decision-id: decision-id }) ERR_DECISION_NOT_FOUND))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-provider tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= effectiveness-rating u1) (<= effectiveness-rating u10)) ERR_INVALID_OUTCOME)
    (asserts! (and (>= adherence-rate u0) (<= adherence-rate u100)) ERR_INVALID_OUTCOME)
    
    ;; Record outcome
    (map-set decision-outcomes
      { decision-id: decision-id }
      {
        actual-outcome: actual-outcome,
        effectiveness-rating: effectiveness-rating,
        adherence-rate: adherence-rate,
        cost-impact: cost-impact,
        time-to-outcome: time-to-outcome,
        recorded-by: tx-sender,
        timestamp: current-time
      }
    )
    
    ;; Update decision as outcome-tracked
    (map-set clinical-decisions
      { decision-id: decision-id }
      (merge decision-data { outcome-tracked: true, quality-score: effectiveness-rating })
    )
    
    ;; Update system quality score
    (update-system-quality-score effectiveness-rating)
    
    ;; Update timestamp
    (var-set current-timestamp current-time)
    
    (ok true)
  )
)

;; Protocol management functions
(define-public (create-clinical-protocol
  (name (string-ascii 100))
  (description (string-ascii 500))
)
  (let
    (
      (protocol-id (var-get next-protocol-id))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-provider tx-sender) ERR_UNAUTHORIZED)
    
    (map-set clinical-protocols
      { protocol-id: protocol-id }
      {
        name: name,
        version: u1,
        description: description,
        effectiveness-score: u0,
        usage-count: u0,
        last-updated: current-time,
        active: true
      }
    )
    
    (var-set next-protocol-id (+ protocol-id u1))
    (var-set total-protocols (+ (var-get total-protocols) u1))
    (var-set current-timestamp current-time)
    
    (ok protocol-id)
  )
)

(define-public (update-protocol-effectiveness
  (protocol-id uint)
  (effectiveness-score uint)
)
  (let
    (
      (protocol-data (unwrap! (map-get? clinical-protocols { protocol-id: protocol-id }) ERR_PROTOCOL_NOT_FOUND))
    )
    (asserts! (is-authorized-provider tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= effectiveness-score u1) (<= effectiveness-score u100)) ERR_INVALID_PROTOCOL)
    
    (map-set clinical-protocols
      { protocol-id: protocol-id }
      (merge protocol-data { 
        effectiveness-score: effectiveness-score,
        usage-count: (+ (get usage-count protocol-data) u1),
        last-updated: (+ (var-get current-timestamp) u1)
      })
    )
    
    (ok true)
  )
)

;; Helper functions
(define-private (update-provider-stats (provider principal))
  (let
    (
      (current-stats (default-to 
        { total-decisions: u0, successful-outcomes: u0, average-confidence: u0, 
          quality-rating: u0, protocol-adherence: u0, last-activity: u0 }
        (map-get? provider-performance { provider: provider })
      ))
    )
    (map-set provider-performance
      { provider: provider }
      (merge current-stats {
        total-decisions: (+ (get total-decisions current-stats) u1),
        last-activity: (+ (var-get current-timestamp) u1)
      })
    )
  )
)

(define-private (update-system-quality-score (new-rating uint))
  (let
    (
      (current-score (var-get system-quality-score))
      (total-decision-count (var-get total-decisions))
    )
    (if (is-eq current-score u0)
      (var-set system-quality-score new-rating)
      (var-set system-quality-score 
        (/ (+ (* current-score total-decision-count) new-rating) (+ total-decision-count u1))
      )
    )
  )
)

;; Read-only functions
(define-read-only (get-clinical-decision (decision-id uint))
  (map-get? clinical-decisions { decision-id: decision-id })
)

(define-read-only (get-decision-outcome (decision-id uint))
  (map-get? decision-outcomes { decision-id: decision-id })
)

(define-read-only (get-clinical-protocol (protocol-id uint))
  (map-get? clinical-protocols { protocol-id: protocol-id })
)

(define-read-only (get-provider-performance (provider principal))
  (map-get? provider-performance { provider: provider })
)

(define-read-only (get-system-stats)
  {
    total-decisions: (var-get total-decisions),
    total-protocols: (var-get total-protocols),
    system-quality-score: (var-get system-quality-score),
    next-decision-id: (var-get next-decision-id),
    next-protocol-id: (var-get next-protocol-id)
  }
)

(define-read-only (calculate-quality-improvement (old-score uint) (new-score uint))
  (if (> new-score old-score)
    (/ (* (- new-score old-score) u100) old-score)
    u0
  )
)



