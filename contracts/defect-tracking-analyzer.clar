
;; title: defect-tracking-analyzer
;; version: 1.0.0
;; summary: Advanced defect tracking and root cause analysis system for manufacturing quality management
;; description: Manages defect identification, trend analysis, corrective actions, and continuous improvement processes

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_DEFECT_NOT_ACTIVE (err u403))
(define-constant ERR_INSUFFICIENT_DATA (err u402))
(define-constant ERR_ACTION_NOT_COMPLETED (err u405))

;; Defect severity levels
(define-constant SEVERITY_LOW u1)
(define-constant SEVERITY_MEDIUM u2)
(define-constant SEVERITY_HIGH u3)
(define-constant SEVERITY_CRITICAL u4)

;; Defect status constants
(define-constant DEFECT_OPEN "OPEN")
(define-constant DEFECT_INVESTIGATING "INVESTIGATING")
(define-constant DEFECT_ACTION_TAKEN "ACTION_TAKEN")
(define-constant DEFECT_RESOLVED "RESOLVED")
(define-constant DEFECT_CLOSED "CLOSED")

;; Root cause categories
(define-constant CAUSE_MATERIAL "MATERIAL")
(define-constant CAUSE_METHOD "METHOD")
(define-constant CAUSE_MACHINE "MACHINE")
(define-constant CAUSE_MANPOWER "MANPOWER")
(define-constant CAUSE_MEASUREMENT "MEASUREMENT")
(define-constant CAUSE_ENVIRONMENT "ENVIRONMENT")

;; Analysis thresholds
(define-constant MIN_DATA_POINTS u5)
(define-constant TREND_ANALYSIS_PERIOD u2160) ;; ~15 days
(define-constant CORRECTIVE_ACTION_DEADLINE u8760) ;; ~2 months

;; data vars
(define-data-var total-defects uint u0)
(define-data-var total-corrective-actions uint u0)
(define-data-var analyzer-active bool true)
(define-data-var defect-rate-threshold uint u5) ;; Max 5% defect rate
(define-data-var analysis-version uint u1)

;; data maps
(define-map defect-records
    { defect-id: uint }
    {
        facility: principal,
        product-type: (string-ascii 100),
        defect-type: (string-ascii 100),
        severity: uint,
        description: (string-ascii 500),
        detected-by: principal,
        detection-date: uint,
        production-batch: (string-ascii 50),
        quantity-affected: uint,
        cost-impact: uint,
        status: (string-ascii 20)
    }
)

(define-map root-cause-analysis
    { analysis-id: uint }
    {
        defect-id: uint,
        root-cause-category: (string-ascii 20),
        root-cause-description: (string-ascii 300),
        contributing-factors: (list 5 (string-ascii 100)),
        analysis-date: uint,
        analyzed-by: principal,
        confidence-level: uint,
        verification-required: bool
    }
)

(define-map corrective-actions
    { action-id: uint }
    {
        defect-id: uint,
        action-description: (string-ascii 300),
        responsible-person: principal,
        target-completion-date: uint,
        actual-completion-date: uint,
        action-status: (string-ascii 20),
        effectiveness-score: uint,
        cost-of-action: uint,
        prevention-measure: bool
    }
)

(define-map defect-trends
    { trend-id: uint }
    {
        facility: principal,
        defect-type: (string-ascii 100),
        trend-period-start: uint,
        trend-period-end: uint,
        defect-count: uint,
        defect-rate: uint,
        trend-direction: (string-ascii 20),
        risk-level: uint,
        recommended-actions: (list 3 (string-ascii 200))
    }
)

(define-map improvement-initiatives
    { initiative-id: uint }
    {
        facility: principal,
        initiative-title: (string-ascii 100),
        description: (string-ascii 400),
        target-defect-types: (list 5 (string-ascii 100)),
        start-date: uint,
        target-completion: uint,
        progress-percentage: uint,
        expected-impact: uint,
        actual-impact: uint,
        initiative-status: (string-ascii 20)
    }
)

(define-map quality-metrics
    { metric-period: uint }
    {
        period-start: uint,
        period-end: uint,
        total-defects: uint,
        critical-defects: uint,
        defect-rate: uint,
        cost-of-quality: uint,
        resolution-time-avg: uint,
        repeat-defects: uint,
        prevention-effectiveness: uint
    }
)

(define-map supplier-quality-tracking
    { supplier-id: (string-ascii 100) }
    {
        supplier-name: (string-ascii 100),
        total-defects-attributed: uint,
        quality-rating: uint,
        improvement-trend: (string-ascii 20),
        last-assessment-date: uint,
        corrective-actions-pending: uint,
        certification-status: (string-ascii 20)
    }
)

(define-data-var next-defect-id uint u1)
(define-data-var next-analysis-id uint u1)
(define-data-var next-action-id uint u1)
(define-data-var next-trend-id uint u1)
(define-data-var next-initiative-id uint u1)
(define-data-var current-metric-period uint u1)

;; public functions

;; Report a new defect
(define-public (report-defect (facility principal) (product-type (string-ascii 100)) (defect-type (string-ascii 100)) (severity uint) (description (string-ascii 500)) (production-batch (string-ascii 50)) (quantity-affected uint) (cost-impact uint))
    (let (
        (defect-id (var-get next-defect-id))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (and (>= severity SEVERITY_LOW) (<= severity SEVERITY_CRITICAL)) ERR_INVALID_INPUT)
        (asserts! (> quantity-affected u0) ERR_INVALID_INPUT)
        
        (map-set defect-records
            { defect-id: defect-id }
            {
                facility: facility,
                product-type: product-type,
                defect-type: defect-type,
                severity: severity,
                description: description,
                detected-by: tx-sender,
                detection-date: block-height,
                production-batch: production-batch,
                quantity-affected: quantity-affected,
                cost-impact: cost-impact,
                status: DEFECT_OPEN
            }
        )
        
        (var-set next-defect-id (+ defect-id u1))
        (var-set total-defects (+ (var-get total-defects) u1))
        
        (ok defect-id)
    )
)

;; Perform root cause analysis
(define-public (perform-root-cause-analysis (defect-id uint) (root-cause-category (string-ascii 20)) (root-cause-description (string-ascii 300)) (contributing-factors (list 5 (string-ascii 100))) (confidence-level uint))
    (let (
        (analysis-id (var-get next-analysis-id))
        (defect (unwrap! (map-get? defect-records { defect-id: defect-id }) ERR_NOT_FOUND))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (or (is-eq (get status defect) DEFECT_OPEN) (is-eq (get status defect) DEFECT_INVESTIGATING)) ERR_INVALID_INPUT)
        (asserts! (and (>= confidence-level u0) (<= confidence-level u100)) ERR_INVALID_INPUT)
        
        (map-set root-cause-analysis
            { analysis-id: analysis-id }
            {
                defect-id: defect-id,
                root-cause-category: root-cause-category,
                root-cause-description: root-cause-description,
                contributing-factors: contributing-factors,
                analysis-date: block-height,
                analyzed-by: tx-sender,
                confidence-level: confidence-level,
                verification-required: (< confidence-level u80)
            }
        )
        
        ;; Update defect status
        (map-set defect-records
            { defect-id: defect-id }
            (merge defect {
                status: DEFECT_INVESTIGATING
            })
        )
        
        (var-set next-analysis-id (+ analysis-id u1))
        (ok analysis-id)
    )
)

;; Create corrective action
(define-public (create-corrective-action (defect-id uint) (action-description (string-ascii 300)) (responsible-person principal) (target-completion-date uint) (cost-of-action uint) (prevention-measure bool))
    (let (
        (action-id (var-get next-action-id))
        (defect (unwrap! (map-get? defect-records { defect-id: defect-id }) ERR_NOT_FOUND))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (> target-completion-date block-height) ERR_INVALID_INPUT)
        (asserts! (not (is-eq (get status defect) DEFECT_CLOSED)) ERR_INVALID_INPUT)
        
        (map-set corrective-actions
            { action-id: action-id }
            {
                defect-id: defect-id,
                action-description: action-description,
                responsible-person: responsible-person,
                target-completion-date: target-completion-date,
                actual-completion-date: u0,
                action-status: "PLANNED",
                effectiveness-score: u0,
                cost-of-action: cost-of-action,
                prevention-measure: prevention-measure
            }
        )
        
        ;; Update defect status
        (map-set defect-records
            { defect-id: defect-id }
            (merge defect {
                status: DEFECT_ACTION_TAKEN
            })
        )
        
        (var-set next-action-id (+ action-id u1))
        (var-set total-corrective-actions (+ (var-get total-corrective-actions) u1))
        
        (ok action-id)
    )
)

;; Complete corrective action
(define-public (complete-corrective-action (action-id uint) (effectiveness-score uint))
    (let (
        (action (unwrap! (map-get? corrective-actions { action-id: action-id }) ERR_NOT_FOUND))
        (defect-id (get defect-id action))
        (defect (unwrap! (map-get? defect-records { defect-id: defect-id }) ERR_NOT_FOUND))
    )
        (asserts! (or (is-eq tx-sender (get responsible-person action)) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get action-status action) "PLANNED") ERR_INVALID_INPUT)
        (asserts! (<= effectiveness-score u100) ERR_INVALID_INPUT)
        
        ;; Update action record
        (map-set corrective-actions
            { action-id: action-id }
            (merge action {
                actual-completion-date: block-height,
                action-status: "COMPLETED",
                effectiveness-score: effectiveness-score
            })
        )
        
        ;; Update defect status if effective
        (if (>= effectiveness-score u70)
            (map-set defect-records
                { defect-id: defect-id }
                (merge defect {
                    status: DEFECT_RESOLVED
                })
            )
            true
        )
        
        (ok true)
    )
)

;; Analyze defect trends
(define-public (analyze-defect-trends (facility principal) (defect-type (string-ascii 100)))
    (let (
        (trend-id (var-get next-trend-id))
        (period-start (- block-height TREND_ANALYSIS_PERIOD))
        (period-end block-height)
        (defect-count (count-defects-in-period facility defect-type period-start period-end))
        (defect-rate (calculate-defect-rate defect-count))
        (trend-direction (determine-trend-direction facility defect-type period-start))
        (risk-level (assess-trend-risk-level defect-rate trend-direction))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (>= defect-count MIN_DATA_POINTS) ERR_INSUFFICIENT_DATA)
        
        (map-set defect-trends
            { trend-id: trend-id }
            {
                facility: facility,
                defect-type: defect-type,
                trend-period-start: period-start,
                trend-period-end: period-end,
                defect-count: defect-count,
                defect-rate: defect-rate,
                trend-direction: trend-direction,
                risk-level: risk-level,
                recommended-actions: (generate-trend-recommendations trend-direction risk-level)
            }
        )
        
        (var-set next-trend-id (+ trend-id u1))
        (ok trend-id)
    )
)

;; Create improvement initiative
(define-public (create-improvement-initiative (facility principal) (initiative-title (string-ascii 100)) (description (string-ascii 400)) (target-defect-types (list 5 (string-ascii 100))) (target-completion uint) (expected-impact uint))
    (let (
        (initiative-id (var-get next-initiative-id))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (> target-completion block-height) ERR_INVALID_INPUT)
        (asserts! (<= expected-impact u100) ERR_INVALID_INPUT)
        
        (map-set improvement-initiatives
            { initiative-id: initiative-id }
            {
                facility: facility,
                initiative-title: initiative-title,
                description: description,
                target-defect-types: target-defect-types,
                start-date: block-height,
                target-completion: target-completion,
                progress-percentage: u0,
                expected-impact: expected-impact,
                actual-impact: u0,
                initiative-status: "ACTIVE"
            }
        )
        
        (var-set next-initiative-id (+ initiative-id u1))
        (ok initiative-id)
    )
)

;; Update initiative progress
(define-public (update-initiative-progress (initiative-id uint) (progress-percentage uint) (actual-impact uint))
    (let (
        (initiative (unwrap! (map-get? improvement-initiatives { initiative-id: initiative-id }) ERR_NOT_FOUND))
        (new-status (if (>= progress-percentage u100) "COMPLETED" "ACTIVE"))
    )
        (asserts! (is-eq (get facility initiative) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (<= progress-percentage u100) ERR_INVALID_INPUT)
        (asserts! (<= actual-impact u100) ERR_INVALID_INPUT)
        
        (map-set improvement-initiatives
            { initiative-id: initiative-id }
            (merge initiative {
                progress-percentage: progress-percentage,
                actual-impact: actual-impact,
                initiative-status: new-status
            })
        )
        
        (ok true)
    )
)

;; Generate quality metrics report
(define-public (generate-quality-report (period-start uint) (period-end uint))
    (let (
        (metric-period (var-get current-metric-period))
        (total-defects-period (count-defects-in-period-all period-start period-end))
        (critical-defects-period (count-critical-defects-in-period period-start period-end))
        (defect-rate-period (calculate-defect-rate total-defects-period))
        (avg-resolution-time (calculate-avg-resolution-time period-start period-end))
        (repeat-defects-count (count-repeat-defects period-start period-end))
        (prevention-effectiveness (calculate-prevention-effectiveness period-start period-end))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (< period-start period-end) ERR_INVALID_INPUT)
        
        (map-set quality-metrics
            { metric-period: metric-period }
            {
                period-start: period-start,
                period-end: period-end,
                total-defects: total-defects-period,
                critical-defects: critical-defects-period,
                defect-rate: defect-rate-period,
                cost-of-quality: (calculate-cost-of-quality period-start period-end),
                resolution-time-avg: avg-resolution-time,
                repeat-defects: repeat-defects-count,
                prevention-effectiveness: prevention-effectiveness
            }
        )
        
        (var-set current-metric-period (+ metric-period u1))
        (ok metric-period)
    )
)

;; read only functions

;; Get defect record
(define-read-only (get-defect-record (defect-id uint))
    (map-get? defect-records { defect-id: defect-id })
)

;; Get root cause analysis
(define-read-only (get-root-cause-analysis (analysis-id uint))
    (map-get? root-cause-analysis { analysis-id: analysis-id })
)

;; Get corrective action
(define-read-only (get-corrective-action (action-id uint))
    (map-get? corrective-actions { action-id: action-id })
)

;; Get defect trend
(define-read-only (get-defect-trend (trend-id uint))
    (map-get? defect-trends { trend-id: trend-id })
)

;; Get improvement initiative
(define-read-only (get-improvement-initiative (initiative-id uint))
    (map-get? improvement-initiatives { initiative-id: initiative-id })
)

;; Get quality metrics
(define-read-only (get-quality-metrics (metric-period uint))
    (map-get? quality-metrics { metric-period: metric-period })
)

;; Get analyzer statistics
(define-read-only (get-analyzer-stats)
    {
        total-defects: (var-get total-defects),
        total-corrective-actions: (var-get total-corrective-actions),
        analyzer-active: (var-get analyzer-active),
        defect-rate-threshold: (var-get defect-rate-threshold),
        analysis-version: (var-get analysis-version)
    }
)

;; Get facility defect summary
(define-read-only (get-facility-defect-summary (facility principal))
    {
        facility: facility,
        defect-summary-available: true
    }
)

;; private functions

;; Helper function to count defects in period
(define-private (count-defects-in-period (facility principal) (defect-type (string-ascii 100)) (start-period uint) (end-period uint))
    u10 ;; Simplified count - would iterate through defect records in real implementation
)

;; Helper function to calculate defect rate
(define-private (calculate-defect-rate (defect-count uint))
    (if (> defect-count u0) (/ (* defect-count u100) u1000) u0) ;; Simplified rate calculation
)

;; Helper function to determine trend direction
(define-private (determine-trend-direction (facility principal) (defect-type (string-ascii 100)) (period-start uint))
    "STABLE" ;; Simplified - would compare with previous periods
)

;; Helper function to assess trend risk level
(define-private (assess-trend-risk-level (defect-rate uint) (trend-direction (string-ascii 20)))
    (if (> defect-rate (var-get defect-rate-threshold))
        u8 ;; High risk
        (if (is-eq trend-direction "INCREASING")
            u6 ;; Medium risk
            u3 ;; Low risk
        )
    )
)

;; Helper function to generate trend recommendations
(define-private (generate-trend-recommendations (trend-direction (string-ascii 20)) (risk-level uint))
    (if (>= risk-level u7)
        (list "IMMEDIATE_INVESTIGATION" "CORRECTIVE_ACTION_REQUIRED" "PRODUCTION_REVIEW")
        (if (>= risk-level u5)
            (list "MONITOR_CLOSELY" "PREVENTIVE_ACTION")
            (list "CONTINUE_MONITORING")
        )
    )
)

;; Helper function to count all defects in period
(define-private (count-defects-in-period-all (start-period uint) (end-period uint))
    u25 ;; Simplified count
)

;; Helper function to count critical defects
(define-private (count-critical-defects-in-period (start-period uint) (end-period uint))
    u3 ;; Simplified count
)

;; Helper function to calculate average resolution time
(define-private (calculate-avg-resolution-time (start-period uint) (end-period uint))
    u720 ;; ~5 days average
)

;; Helper function to count repeat defects
(define-private (count-repeat-defects (start-period uint) (end-period uint))
    u2 ;; Simplified count
)

;; Helper function to calculate prevention effectiveness
(define-private (calculate-prevention-effectiveness (start-period uint) (end-period uint))
    u75 ;; 75% effectiveness
)

;; Helper function to calculate cost of quality
(define-private (calculate-cost-of-quality (start-period uint) (end-period uint))
    u50000 ;; Simplified cost calculation
)
