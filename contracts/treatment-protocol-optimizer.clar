;; Treatment Protocol Optimizer
;; Optimize treatment protocols and care pathways, analyze clinical outcomes,
;; update best practices, coordinate care standards, and maximize treatment effectiveness

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_PROTOCOL (err u101))
(define-constant ERR_PROTOCOL_EXISTS (err u102))
(define-constant ERR_PROTOCOL_NOT_FOUND (err u103))
(define-constant ERR_INVALID_OUTCOME (err u104))
(define-constant ERR_INVALID_METRIC (err u105))
(define-constant ERR_PATHWAY_NOT_FOUND (err u106))

;; Data structures
(define-map treatment-protocols
  { protocol-id: uint }
  {
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    version: uint,
    description: (string-ascii 500),
    effectiveness-rate: uint,
    cost-efficiency: uint,
    patient-satisfaction: uint,
    adoption-rate: uint,
    total-applications: uint,
    success-count: uint,
    last-updated: uint,
    status: (string-ascii 20)
  }
)

(define-map care-pathways
  { pathway-id: uint }
  {
    protocol-id: uint,
    step-number: uint,
    action-description: (string-ascii 300),
    expected-duration: uint,
    cost-estimate: uint,
    success-probability: uint,
    alternative-actions: (string-ascii 200),
    required-resources: (string-ascii 100)
  }
)

(define-map protocol-outcomes
  { outcome-id: uint }
  {
    protocol-id: uint,
    patient-hash: (buff 32),
    treatment-start: uint,
    treatment-end: uint,
    final-outcome: (string-ascii 100),
    effectiveness-score: uint,
    cost-actual: uint,
    satisfaction-score: uint,
    complications: bool,
    readmission: bool,
    recorded-by: principal
  }
)

(define-map protocol-analytics
  { protocol-id: uint }
  {
    total-patients: uint,
    success-rate: uint,
    average-cost: uint,
    average-duration: uint,
    complication-rate: uint,
    readmission-rate: uint,
    satisfaction-average: uint,
    trend-direction: (string-ascii 20),
    last-analysis: uint
  }
)

(define-map best-practices
  { practice-id: uint }
  {
    title: (string-ascii 100),
    category: (string-ascii 50),
    description: (string-ascii 500),
    evidence-level: (string-ascii 20),
    implementation-steps: (string-ascii 400),
    impact-score: uint,
    adoption-difficulty: uint,
    created-by: principal,
    approved: bool
  }
)

(define-map authorized-optimizers principal bool)

;; Data variables
(define-data-var next-protocol-id uint u1)
(define-data-var next-pathway-id uint u1)
(define-data-var next-outcome-id uint u1)
(define-data-var next-practice-id uint u1)
(define-data-var total-protocols uint u0)
(define-data-var system-effectiveness uint u0)
(define-data-var optimization-threshold uint u80)
(define-data-var current-timestamp uint u0)

;; Authorization functions
(define-public (authorize-optimizer (optimizer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set authorized-optimizers optimizer true))
  )
)

(define-public (revoke-optimizer (optimizer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set authorized-optimizers optimizer false))
  )
)

(define-read-only (is-authorized-optimizer (optimizer principal))
  (default-to false (map-get? authorized-optimizers optimizer))
)

;; Protocol management functions
(define-public (create-treatment-protocol
  (name (string-ascii 100))
  (specialty (string-ascii 50))
  (description (string-ascii 500))
)
  (let
    (
      (protocol-id (var-get next-protocol-id))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? treatment-protocols { protocol-id: protocol-id })) ERR_PROTOCOL_EXISTS)
    
    (map-set treatment-protocols
      { protocol-id: protocol-id }
      {
        name: name,
        specialty: specialty,
        version: u1,
        description: description,
        effectiveness-rate: u0,
        cost-efficiency: u0,
        patient-satisfaction: u0,
        adoption-rate: u0,
        total-applications: u0,
        success-count: u0,
        last-updated: current-time,
        status: "active"
      }
    )
    
    ;; Initialize analytics
    (map-set protocol-analytics
      { protocol-id: protocol-id }
      {
        total-patients: u0,
        success-rate: u0,
        average-cost: u0,
        average-duration: u0,
        complication-rate: u0,
        readmission-rate: u0,
        satisfaction-average: u0,
        trend-direction: "stable",
        last-analysis: current-time
      }
    )
    
    (var-set next-protocol-id (+ protocol-id u1))
    (var-set total-protocols (+ (var-get total-protocols) u1))
    (var-set current-timestamp current-time)
    
    (ok protocol-id)
  )
)

(define-public (add-care-pathway-step
  (protocol-id uint)
  (step-number uint)
  (action-description (string-ascii 300))
  (expected-duration uint)
  (cost-estimate uint)
  (success-probability uint)
  (alternative-actions (string-ascii 200))
  (required-resources (string-ascii 100))
)
  (let
    (
      (pathway-id (var-get next-pathway-id))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? treatment-protocols { protocol-id: protocol-id })) ERR_PROTOCOL_NOT_FOUND)
    (asserts! (and (>= success-probability u0) (<= success-probability u100)) ERR_INVALID_PROTOCOL)
    
    (map-set care-pathways
      { pathway-id: pathway-id }
      {
        protocol-id: protocol-id,
        step-number: step-number,
        action-description: action-description,
        expected-duration: expected-duration,
        cost-estimate: cost-estimate,
        success-probability: success-probability,
        alternative-actions: alternative-actions,
        required-resources: required-resources
      }
    )
    
    (var-set next-pathway-id (+ pathway-id u1))
    
    (ok pathway-id)
  )
)

(define-public (record-protocol-outcome
  (protocol-id uint)
  (patient-hash (buff 32))
  (treatment-start uint)
  (treatment-end uint)
  (final-outcome (string-ascii 100))
  (effectiveness-score uint)
  (cost-actual uint)
  (satisfaction-score uint)
  (complications bool)
  (readmission bool)
)
  (let
    (
      (outcome-id (var-get next-outcome-id))
      (protocol-data (unwrap! (map-get? treatment-protocols { protocol-id: protocol-id }) ERR_PROTOCOL_NOT_FOUND))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= effectiveness-score u1) (<= effectiveness-score u10)) ERR_INVALID_OUTCOME)
    (asserts! (and (>= satisfaction-score u1) (<= satisfaction-score u10)) ERR_INVALID_OUTCOME)
    
    ;; Record outcome
    (map-set protocol-outcomes
      { outcome-id: outcome-id }
      {
        protocol-id: protocol-id,
        patient-hash: patient-hash,
        treatment-start: treatment-start,
        treatment-end: treatment-end,
        final-outcome: final-outcome,
        effectiveness-score: effectiveness-score,
        cost-actual: cost-actual,
        satisfaction-score: satisfaction-score,
        complications: complications,
        readmission: readmission,
        recorded-by: tx-sender
      }
    )
    
    ;; Update protocol statistics
    (update-protocol-stats protocol-id effectiveness-score satisfaction-score complications readmission)
    
    (var-set next-outcome-id (+ outcome-id u1))
    
    (ok outcome-id)
  )
)

(define-public (optimize-protocol
  (protocol-id uint)
  (optimization-type (string-ascii 50))
  (improvement-description (string-ascii 300))
)
  (let
    (
      (protocol-data (unwrap! (map-get? treatment-protocols { protocol-id: protocol-id }) ERR_PROTOCOL_NOT_FOUND))
      (analytics (unwrap! (map-get? protocol-analytics { protocol-id: protocol-id }) ERR_PROTOCOL_NOT_FOUND))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    
    ;; Update protocol version and status
    (map-set treatment-protocols
      { protocol-id: protocol-id }
      (merge protocol-data {
        version: (+ (get version protocol-data) u1),
        last-updated: current-time,
        status: "optimized"
      })
    )
    
    ;; Check if protocol meets optimization threshold
    (let
      (
        (should-recommend (>= (get success-rate analytics) (var-get optimization-threshold)))
      )
      (if should-recommend
        (begin
          (unwrap-panic (create-best-practice 
            protocol-id 
            optimization-type 
            "Healthcare" 
            improvement-description
            "High" 
            improvement-description 
            u8 
            u3))
          (ok true))
        (ok false)
      )
    )
  )
)

(define-public (create-best-practice
  (protocol-id uint)
  (title (string-ascii 100))
  (category (string-ascii 50))
  (description (string-ascii 500))
  (evidence-level (string-ascii 20))
  (implementation-steps (string-ascii 400))
  (impact-score uint)
  (adoption-difficulty uint)
)
  (let
    (
      (practice-id (var-get next-practice-id))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= impact-score u1) (<= impact-score u10)) ERR_INVALID_METRIC)
    (asserts! (and (>= adoption-difficulty u1) (<= adoption-difficulty u10)) ERR_INVALID_METRIC)
    
    (map-set best-practices
      { practice-id: practice-id }
      {
        title: title,
        category: category,
        description: description,
        evidence-level: evidence-level,
        implementation-steps: implementation-steps,
        impact-score: impact-score,
        adoption-difficulty: adoption-difficulty,
        created-by: tx-sender,
        approved: false
      }
    )
    
    (var-set next-practice-id (+ practice-id u1))
    
    (ok practice-id)
  )
)

;; Helper functions
(define-private (update-protocol-stats 
  (protocol-id uint) 
  (effectiveness-score uint) 
  (satisfaction-score uint)
  (complications bool)
  (readmission bool)
)
  (let
    (
      (current-analytics (unwrap-panic (map-get? protocol-analytics { protocol-id: protocol-id })))
      (total-patients (+ (get total-patients current-analytics) u1))
      (new-success-rate (if (>= effectiveness-score u7) 
                         (/ (+ (* (get success-rate current-analytics) (get total-patients current-analytics)) u100) total-patients)
                         (/ (* (get success-rate current-analytics) (get total-patients current-analytics)) total-patients)))
    )
    (map-set protocol-analytics
      { protocol-id: protocol-id }
      (merge current-analytics {
        total-patients: total-patients,
        success-rate: new-success-rate,
        satisfaction-average: (/ (+ (* (get satisfaction-average current-analytics) (get total-patients current-analytics)) satisfaction-score) total-patients),
        complication-rate: (if complications 
                            (/ (+ (* (get complication-rate current-analytics) (get total-patients current-analytics)) u100) total-patients)
                            (/ (* (get complication-rate current-analytics) (get total-patients current-analytics)) total-patients)),
        readmission-rate: (if readmission
                           (/ (+ (* (get readmission-rate current-analytics) (get total-patients current-analytics)) u100) total-patients)
                           (/ (* (get readmission-rate current-analytics) (get total-patients current-analytics)) total-patients)),
        last-analysis: (+ (var-get current-timestamp) u1)
      })
    )
  )
)

;; Read-only functions
(define-read-only (get-treatment-protocol (protocol-id uint))
  (map-get? treatment-protocols { protocol-id: protocol-id })
)

(define-read-only (get-care-pathway (pathway-id uint))
  (map-get? care-pathways { pathway-id: pathway-id })
)

(define-read-only (get-protocol-outcome (outcome-id uint))
  (map-get? protocol-outcomes { outcome-id: outcome-id })
)

(define-read-only (get-protocol-analytics (protocol-id uint))
  (map-get? protocol-analytics { protocol-id: protocol-id })
)

(define-read-only (get-best-practice (practice-id uint))
  (map-get? best-practices { practice-id: practice-id })
)

(define-read-only (get-system-metrics)
  {
    total-protocols: (var-get total-protocols),
    system-effectiveness: (var-get system-effectiveness),
    optimization-threshold: (var-get optimization-threshold),
    next-protocol-id: (var-get next-protocol-id),
    next-practice-id: (var-get next-practice-id)
  }
)

(define-read-only (calculate-cost-efficiency (expected-cost uint) (actual-cost uint))
  (if (<= actual-cost expected-cost)
    (/ (* (- expected-cost actual-cost) u100) expected-cost)
    u0
  )
)

