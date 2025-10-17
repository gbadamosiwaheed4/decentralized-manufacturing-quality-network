
;; title: quality-standards-enforcer
;; version: 1.0.0
;; summary: Manufacturing quality standards enforcement across facilities with compliance monitoring
;; description: Manages quality protocols, inspections, certifications, and regulatory compliance across manufacturing network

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
(define-constant ERR_FACILITY_NOT_ACTIVE (err u403))
(define-constant ERR_INSUFFICIENT_PERMISSIONS (err u402))
(define-constant ERR_INSPECTION_FAILED (err u405))
(define-constant ERR_CERTIFICATION_EXPIRED (err u406))

;; Quality standard levels
(define-constant QUALITY_LEVEL_BASIC u1)
(define-constant QUALITY_LEVEL_STANDARD u2)
(define-constant QUALITY_LEVEL_PREMIUM u3)
(define-constant QUALITY_LEVEL_CERTIFIED u4)

;; Inspection status constants
(define-constant INSPECTION_PENDING "PENDING")
(define-constant INSPECTION_IN_PROGRESS "IN_PROGRESS")
(define-constant INSPECTION_PASSED "PASSED")
(define-constant INSPECTION_FAILED "FAILED")
(define-constant INSPECTION_REQUIRES_RETEST "RETEST")

;; Certification validity period (in blocks)
(define-constant CERTIFICATION_VALIDITY_PERIOD u52560) ;; ~1 year assuming 10 min blocks
(define-constant INSPECTION_FREQUENCY u4380) ;; ~1 month

;; data vars
(define-data-var total-facilities uint u0)
(define-data-var total-inspections uint u0)
(define-data-var network-active bool true)
(define-data-var quality-threshold uint u85) ;; Minimum quality score (out of 100)
(define-data-var compliance-version uint u1)

;; data maps
(define-map manufacturing-facilities
    { facility-id: principal }
    {
        facility-name: (string-ascii 100),
        location: (string-ascii 100),
        quality-level: uint,
        certification-status: (string-ascii 20),
        certification-expiry: uint,
        is-active: bool,
        registration-block: uint,
        last-inspection-block: uint,
        compliance-score: uint
    }
)

(define-map quality-standards
    { standard-id: uint }
    {
        standard-name: (string-ascii 100),
        description: (string-ascii 200),
        minimum-score: uint,
        created-by: principal,
        creation-block: uint,
        is-mandatory: bool,
        industry-type: (string-ascii 50)
    }
)

(define-map inspection-records
    { inspection-id: uint }
    {
        facility: principal,
        inspector: principal,
        inspection-type: (string-ascii 50),
        status: (string-ascii 20),
        quality-score: uint,
        findings: (string-ascii 500),
        inspection-date: uint,
        next-inspection-due: uint,
        corrective-actions-required: bool
    }
)

(define-map quality-certifications
    { certification-id: uint }
    {
        facility: principal,
        certification-type: (string-ascii 50),
        issuing-body: (string-ascii 100),
        issued-date: uint,
        expiry-date: uint,
        certification-status: (string-ascii 20),
        compliance-level: uint
    }
)

(define-map compliance-violations
    { violation-id: uint }
    {
        facility: principal,
        violation-type: (string-ascii 100),
        severity: (string-ascii 20),
        description: (string-ascii 300),
        detected-date: uint,
        resolution-deadline: uint,
        resolved: bool,
        penalty-amount: uint
    }
)

(define-map inspector-registry
    { inspector-id: principal }
    {
        inspector-name: (string-ascii 100),
        qualification-level: uint,
        specialized-areas: (list 5 (string-ascii 50)),
        certification-expiry: uint,
        is-authorized: bool,
        total-inspections: uint
    }
)

(define-data-var next-standard-id uint u1)
(define-data-var next-inspection-id uint u1)
(define-data-var next-certification-id uint u1)
(define-data-var next-violation-id uint u1)

;; public functions

;; Register a new manufacturing facility
(define-public (register-facility (facility-name (string-ascii 100)) (location (string-ascii 100)) (quality-level uint))
    (let (
        (facility tx-sender)
        (existing-facility (map-get? manufacturing-facilities { facility-id: facility }))
    )
        (asserts! (is-none existing-facility) ERR_ALREADY_EXISTS)
        (asserts! (var-get network-active) ERR_UNAUTHORIZED)
        (asserts! (and (>= quality-level QUALITY_LEVEL_BASIC) (<= quality-level QUALITY_LEVEL_CERTIFIED)) ERR_INVALID_INPUT)
        
        (map-set manufacturing-facilities
            { facility-id: facility }
            {
                facility-name: facility-name,
                location: location,
                quality-level: quality-level,
                certification-status: "PENDING",
                certification-expiry: u0,
                is-active: true,
                registration-block: block-height,
                last-inspection-block: u0,
                compliance-score: u0
            }
        )
        
        (var-set total-facilities (+ (var-get total-facilities) u1))
        (ok true)
    )
)

;; Create a new quality standard
(define-public (create-quality-standard (standard-name (string-ascii 100)) (description (string-ascii 200)) (minimum-score uint) (is-mandatory bool) (industry-type (string-ascii 50)))
    (let (
        (standard-id (var-get next-standard-id))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (> minimum-score u0) (<= minimum-score u100)) ERR_INVALID_INPUT)
        
        (map-set quality-standards
            { standard-id: standard-id }
            {
                standard-name: standard-name,
                description: description,
                minimum-score: minimum-score,
                created-by: tx-sender,
                creation-block: block-height,
                is-mandatory: is-mandatory,
                industry-type: industry-type
            }
        )
        
        (var-set next-standard-id (+ standard-id u1))
        (ok standard-id)
    )
)

;; Register a quality inspector
(define-public (register-inspector (inspector-name (string-ascii 100)) (qualification-level uint) (specialized-areas (list 5 (string-ascii 50))))
    (let (
        (inspector tx-sender)
        (existing-inspector (map-get? inspector-registry { inspector-id: inspector }))
    )
        (asserts! (is-none existing-inspector) ERR_ALREADY_EXISTS)
        (asserts! (and (>= qualification-level u1) (<= qualification-level u5)) ERR_INVALID_INPUT)
        
        (map-set inspector-registry
            { inspector-id: inspector }
            {
                inspector-name: inspector-name,
                qualification-level: qualification-level,
                specialized-areas: specialized-areas,
                certification-expiry: (+ block-height CERTIFICATION_VALIDITY_PERIOD),
                is-authorized: true,
                total-inspections: u0
            }
        )
        
        (ok true)
    )
)

;; Schedule a quality inspection
(define-public (schedule-inspection (facility principal) (inspection-type (string-ascii 50)))
    (let (
        (inspection-id (var-get next-inspection-id))
        (facility-data (unwrap! (map-get? manufacturing-facilities { facility-id: facility }) ERR_NOT_FOUND))
        (inspector-data (unwrap! (map-get? inspector-registry { inspector-id: tx-sender }) ERR_NOT_FOUND))
    )
        (asserts! (get is-active facility-data) ERR_FACILITY_NOT_ACTIVE)
        (asserts! (get is-authorized inspector-data) ERR_INSUFFICIENT_PERMISSIONS)
        (asserts! (var-get network-active) ERR_UNAUTHORIZED)
        
        (map-set inspection-records
            { inspection-id: inspection-id }
            {
                facility: facility,
                inspector: tx-sender,
                inspection-type: inspection-type,
                status: INSPECTION_PENDING,
                quality-score: u0,
                findings: "",
                inspection-date: block-height,
                next-inspection-due: (+ block-height INSPECTION_FREQUENCY),
                corrective-actions-required: false
            }
        )
        
        (var-set next-inspection-id (+ inspection-id u1))
        (var-set total-inspections (+ (var-get total-inspections) u1))
        (ok inspection-id)
    )
)

;; Complete an inspection with results
(define-public (complete-inspection (inspection-id uint) (quality-score uint) (findings (string-ascii 500)) (corrective-actions-required bool))
    (let (
        (inspection (unwrap! (map-get? inspection-records { inspection-id: inspection-id }) ERR_NOT_FOUND))
        (status (if (>= quality-score (var-get quality-threshold)) INSPECTION_PASSED INSPECTION_FAILED))
        (facility (get facility inspection))
        (facility-data (unwrap! (map-get? manufacturing-facilities { facility-id: facility }) ERR_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender (get inspector inspection)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status inspection) INSPECTION_PENDING) ERR_INVALID_INPUT)
        (asserts! (<= quality-score u100) ERR_INVALID_INPUT)
        
        ;; Update inspection record
        (map-set inspection-records
            { inspection-id: inspection-id }
            (merge inspection {
                status: status,
                quality-score: quality-score,
                findings: findings,
                corrective-actions-required: corrective-actions-required
            })
        )
        
        ;; Update facility compliance score
        (map-set manufacturing-facilities
            { facility-id: facility }
            (merge facility-data {
                compliance-score: quality-score,
                last-inspection-block: block-height
            })
        )
        
        ;; Update inspector statistics
        (match (map-get? inspector-registry { inspector-id: tx-sender })
            inspector-data (map-set inspector-registry
                { inspector-id: tx-sender }
                (merge inspector-data {
                    total-inspections: (+ (get total-inspections inspector-data) u1)
                })
            )
            false
        )
        
        (ok inspection-id)
    )
)

;; Issue quality certification
(define-public (issue-certification (facility principal) (certification-type (string-ascii 50)) (issuing-body (string-ascii 100)) (compliance-level uint))
    (let (
        (certification-id (var-get next-certification-id))
        (facility-data (unwrap! (map-get? manufacturing-facilities { facility-id: facility }) ERR_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (get is-active facility-data) ERR_FACILITY_NOT_ACTIVE)
        (asserts! (>= (get compliance-score facility-data) (var-get quality-threshold)) ERR_INSPECTION_FAILED)
        (asserts! (and (>= compliance-level u1) (<= compliance-level u5)) ERR_INVALID_INPUT)
        
        (map-set quality-certifications
            { certification-id: certification-id }
            {
                facility: facility,
                certification-type: certification-type,
                issuing-body: issuing-body,
                issued-date: block-height,
                expiry-date: (+ block-height CERTIFICATION_VALIDITY_PERIOD),
                certification-status: "VALID",
                compliance-level: compliance-level
            }
        )
        
        ;; Update facility certification status
        (map-set manufacturing-facilities
            { facility-id: facility }
            (merge facility-data {
                certification-status: "CERTIFIED",
                certification-expiry: (+ block-height CERTIFICATION_VALIDITY_PERIOD)
            })
        )
        
        (var-set next-certification-id (+ certification-id u1))
        (ok certification-id)
    )
)

;; Report compliance violation
(define-public (report-violation (facility principal) (violation-type (string-ascii 100)) (severity (string-ascii 20)) (description (string-ascii 300)) (penalty-amount uint))
    (let (
        (violation-id (var-get next-violation-id))
        (facility-data (unwrap! (map-get? manufacturing-facilities { facility-id: facility }) ERR_NOT_FOUND))
        (resolution-deadline (+ block-height u4380)) ;; 30 days
    )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-some (map-get? inspector-registry { inspector-id: tx-sender }))) ERR_UNAUTHORIZED)
        (asserts! (get is-active facility-data) ERR_FACILITY_NOT_ACTIVE)
        
        (map-set compliance-violations
            { violation-id: violation-id }
            {
                facility: facility,
                violation-type: violation-type,
                severity: severity,
                description: description,
                detected-date: block-height,
                resolution-deadline: resolution-deadline,
                resolved: false,
                penalty-amount: penalty-amount
            }
        )
        
        (var-set next-violation-id (+ violation-id u1))
        (ok violation-id)
    )
)

;; Resolve compliance violation
(define-public (resolve-violation (violation-id uint) (resolution-notes (string-ascii 300)))
    (let (
        (violation (unwrap! (map-get? compliance-violations { violation-id: violation-id }) ERR_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender (get facility violation)) ERR_UNAUTHORIZED)
        (asserts! (not (get resolved violation)) ERR_INVALID_INPUT)
        
        (map-set compliance-violations
            { violation-id: violation-id }
            (merge violation {
                resolved: true
            })
        )
        
        (ok true)
    )
)

;; Update network quality threshold
(define-public (update-quality-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (> new-threshold u0) (<= new-threshold u100)) ERR_INVALID_INPUT)
        
        (var-set quality-threshold new-threshold)
        (var-set compliance-version (+ (var-get compliance-version) u1))
        (ok true)
    )
)

;; read only functions

;; Get facility information
(define-read-only (get-facility-info (facility principal))
    (map-get? manufacturing-facilities { facility-id: facility })
)

;; Get quality standard details
(define-read-only (get-quality-standard (standard-id uint))
    (map-get? quality-standards { standard-id: standard-id })
)

;; Get inspection record
(define-read-only (get-inspection-record (inspection-id uint))
    (map-get? inspection-records { inspection-id: inspection-id })
)

;; Get certification details
(define-read-only (get-certification (certification-id uint))
    (map-get? quality-certifications { certification-id: certification-id })
)

;; Get violation details
(define-read-only (get-violation (violation-id uint))
    (map-get? compliance-violations { violation-id: violation-id })
)

;; Get inspector information
(define-read-only (get-inspector-info (inspector principal))
    (map-get? inspector-registry { inspector-id: inspector })
)

;; Get network statistics
(define-read-only (get-network-stats)
    {
        total-facilities: (var-get total-facilities),
        total-inspections: (var-get total-inspections),
        network-active: (var-get network-active),
        quality-threshold: (var-get quality-threshold),
        compliance-version: (var-get compliance-version)
    }
)

;; Check if facility is compliant
(define-read-only (is-facility-compliant (facility principal))
    (match (map-get? manufacturing-facilities { facility-id: facility })
        facility-data (and
            (get is-active facility-data)
            (>= (get compliance-score facility-data) (var-get quality-threshold))
            (> (get certification-expiry facility-data) block-height)
        )
        false
    )
)

;; Get facility compliance status
(define-read-only (get-compliance-status (facility principal))
    (match (map-get? manufacturing-facilities { facility-id: facility })
        facility-data {
            is-compliant: (and
                (get is-active facility-data)
                (>= (get compliance-score facility-data) (var-get quality-threshold))
                (> (get certification-expiry facility-data) block-height)
            ),
            compliance-score: (get compliance-score facility-data),
            certification-status: (get certification-status facility-data),
            last-inspection: (get last-inspection-block facility-data)
        }
        {
            is-compliant: false,
            compliance-score: u0,
            certification-status: "NOT_REGISTERED",
            last-inspection: u0
        }
    )
)

;; private functions

;; Helper function to calculate compliance score
(define-private (calculate-compliance-score (inspection-score uint) (previous-score uint))
    (/ (+ (* previous-score u7) (* inspection-score u3)) u10) ;; Weighted average
)

;; Helper function to determine certification level
(define-private (determine-certification-level (compliance-score uint))
    (if (>= compliance-score u95)
        QUALITY_LEVEL_CERTIFIED
        (if (>= compliance-score u85)
            QUALITY_LEVEL_PREMIUM
            (if (>= compliance-score u70)
                QUALITY_LEVEL_STANDARD
                QUALITY_LEVEL_BASIC
            )
        )
    )
)

;; Helper function to check inspector authorization
(define-private (is-inspector-authorized (inspector principal))
    (match (map-get? inspector-registry { inspector-id: inspector })
        inspector-data (and
            (get is-authorized inspector-data)
            (> (get certification-expiry inspector-data) block-height)
        )
        false
    )
)
