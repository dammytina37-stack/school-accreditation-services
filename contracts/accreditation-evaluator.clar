;; School Accreditation Evaluation Platform
;; Manages self-study coordination, site visits, compliance tracking, and report generation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-school-not-found (err u101))
(define-constant err-evaluation-not-found (err u102))
(define-constant err-unauthorized-access (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-visit-not-scheduled (err u105))

;; Data Variables
(define-data-var school-counter uint u0)
(define-data-var evaluation-counter uint u0)
(define-data-var visit-counter uint u0)

;; Data Maps
(define-map schools
    { school-id: uint }
    {
        name: (string-ascii 200),
        institution-type: (string-ascii 50),
        location: (string-ascii 100),
        administrator: principal,
        accreditation-status: (string-ascii 20),
        last-evaluation: uint,
        expiration-date: uint,
        registration-date: uint
    }
)

(define-map evaluations
    { evaluation-id: uint }
    {
        school-id: uint,
        evaluation-type: (string-ascii 30),
        evaluator: principal,
        status: (string-ascii 20),
        self-study-submitted: bool,
        compliance-score: uint,
        created-date: uint,
        completion-date: uint
    }
)

(define-map site-visits
    { visit-id: uint }
    {
        evaluation-id: uint,
        visit-date: uint,
        team-lead: principal,
        team-size: uint,
        visit-duration: uint,
        findings-summary: (string-ascii 500),
        recommendations: uint,
        status: (string-ascii 20)
    }
)

(define-map compliance-standards
    { standard-id: uint }
    {
        category: (string-ascii 100),
        description: (string-ascii 300),
        weight: uint,
        required-evidence: uint,
        minimum-score: uint
    }
)

(define-map evaluation-results
    { evaluation-id: uint, standard-id: uint }
    {
        score: uint,
        evidence-count: uint,
        notes: (string-ascii 300),
        reviewer: principal
    }
)

;; Public Functions
(define-public (register-school (name (string-ascii 200)) (institution-type (string-ascii 50)) (location (string-ascii 100)))
    (let
        (
            (school-id (+ (var-get school-counter) u1))
        )
        (map-set schools
            { school-id: school-id }
            {
                name: name,
                institution-type: institution-type,
                location: location,
                administrator: tx-sender,
                accreditation-status: "pending",
                last-evaluation: u0,
                expiration-date: u0,
                registration-date: stacks-block-height
            }
        )
        
        (var-set school-counter school-id)
        (ok school-id)
    )
)

(define-public (initiate-evaluation (school-id uint) (evaluation-type (string-ascii 30)))
    (let
        (
            (school (unwrap! (map-get? schools { school-id: school-id }) err-school-not-found))
            (evaluation-id (+ (var-get evaluation-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set evaluations
            { evaluation-id: evaluation-id }
            {
                school-id: school-id,
                evaluation-type: evaluation-type,
                evaluator: tx-sender,
                status: "initiated",
                self-study-submitted: false,
                compliance-score: u0,
                created-date: stacks-block-height,
                completion-date: u0
            }
        )
        
        (var-set evaluation-counter evaluation-id)
        (ok evaluation-id)
    )
)

(define-public (submit-self-study (evaluation-id uint))
    (let
        (
            (evaluation (unwrap! (map-get? evaluations { evaluation-id: evaluation-id }) err-evaluation-not-found))
            (school (unwrap! (map-get? schools { school-id: (get school-id evaluation) }) err-school-not-found))
        )
        (asserts! (is-eq (get administrator school) tx-sender) err-unauthorized-access)
        
        (map-set evaluations
            { evaluation-id: evaluation-id }
            (merge evaluation { 
                self-study-submitted: true,
                status: "self-study-complete"
            })
        )
        
        (ok true)
    )
)

(define-public (schedule-site-visit (evaluation-id uint) (visit-date uint) (team-size uint) (duration uint))
    (let
        (
            (evaluation (unwrap! (map-get? evaluations { evaluation-id: evaluation-id }) err-evaluation-not-found))
            (visit-id (+ (var-get visit-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (get self-study-submitted evaluation) err-invalid-status)
        
        (map-set site-visits
            { visit-id: visit-id }
            {
                evaluation-id: evaluation-id,
                visit-date: visit-date,
                team-lead: tx-sender,
                team-size: team-size,
                visit-duration: duration,
                findings-summary: "",
                recommendations: u0,
                status: "scheduled"
            }
        )
        
        (map-set evaluations
            { evaluation-id: evaluation-id }
            (merge evaluation { status: "visit-scheduled" })
        )
        
        (var-set visit-counter visit-id)
        (ok visit-id)
    )
)

(define-public (complete-evaluation (evaluation-id uint) (compliance-score uint) (accreditation-decision (string-ascii 20)))
    (let
        (
            (evaluation (unwrap! (map-get? evaluations { evaluation-id: evaluation-id }) err-evaluation-not-found))
            (school (unwrap! (map-get? schools { school-id: (get school-id evaluation) }) err-school-not-found))
            (expiration-date (+ stacks-block-height u52560)) ;; ~1 year in blocks
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Update evaluation
        (map-set evaluations
            { evaluation-id: evaluation-id }
            (merge evaluation { 
                status: "completed",
                compliance-score: compliance-score,
                completion-date: stacks-block-height
            })
        )
        
        ;; Update school accreditation status
        (map-set schools
            { school-id: (get school-id evaluation) }
            (merge school {
                accreditation-status: accreditation-decision,
                last-evaluation: stacks-block-height,
                expiration-date: expiration-date
            })
        )
        
        (ok compliance-score)
    )
)

(define-public (add-compliance-standard (category (string-ascii 100)) (description (string-ascii 300)) 
                                       (weight uint) (required-evidence uint) (minimum-score uint))
    (let
        (
            (standard-id (+ (var-get evaluation-counter) u1)) ;; Reusing counter for simplicity
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set compliance-standards
            { standard-id: standard-id }
            {
                category: category,
                description: description,
                weight: weight,
                required-evidence: required-evidence,
                minimum-score: minimum-score
            }
        )
        
        (ok standard-id)
    )
)

;; Read-only Functions
(define-read-only (get-school (school-id uint))
    (map-get? schools { school-id: school-id })
)

(define-read-only (get-evaluation (evaluation-id uint))
    (map-get? evaluations { evaluation-id: evaluation-id })
)

(define-read-only (get-site-visit (visit-id uint))
    (map-get? site-visits { visit-id: visit-id })
)

(define-read-only (get-compliance-standard (standard-id uint))
    (map-get? compliance-standards { standard-id: standard-id })
)

(define-read-only (get-school-counter)
    (var-get school-counter)
)

(define-read-only (get-evaluation-counter)
    (var-get evaluation-counter)
)
