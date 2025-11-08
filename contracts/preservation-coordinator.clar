;; Preservation Coordinator Contract
;; Manages historic property registrations, renovation permits, tax credits, and preservation standards

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-property-not-found (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-permit-not-found (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-not-reviewer (err u106))
(define-constant err-already-reviewed (err u107))

;; Designation Levels
(define-constant designation-national u1)
(define-constant designation-state u2)
(define-constant designation-local u3)

;; Data Variables
(define-data-var property-counter uint u0)
(define-data-var permit-counter uint u0)
(define-data-var total-properties uint u0)
(define-data-var total-permits uint u0)
(define-data-var total-tax-credits uint u0)
(define-data-var tax-credit-rate uint u20) ;; 20% standard rate

;; Historic Property Registry
(define-map historic-properties
    uint
    {
        owner: principal,
        designation-level: uint,
        registration-date: uint,
        property-name: (string-ascii 100),
        active: bool
    }
)

;; Renovation Permits
(define-map renovation-permits
    uint
    {
        property-id: uint,
        applicant: principal,
        renovation-cost: uint,
        status: (string-ascii 20),
        reviewer: (optional principal),
        reviewed-at: (optional uint),
        approved: bool,
        permit-issued: bool,
        applied-at: uint,
        notes: (string-ascii 200)
    }
)

;; Tax Credit Records
(define-map tax-credits
    uint
    {
        permit-id: uint,
        credit-amount: uint,
        awarded-at: uint,
        claimed: bool
    }
)

;; Expert Reviewers
(define-map reviewers
    principal
    {
        active: bool,
        specialization: (string-ascii 50),
        reviews-completed: uint
    }
)

;; Property Modifications History
(define-map modification-history
    uint
    {
        property-id: uint,
        permit-id: uint,
        modification-type: (string-ascii 100),
        completed-at: uint
    }
)

;; Property Registration Functions

;; Register historic property
(define-public (register-property (owner principal) (designation uint) (property-name (string-ascii 100)))
    (let
        (
            (new-property-id (+ (var-get property-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (and (>= designation designation-national) (<= designation designation-local)) err-invalid-status)
        
        (map-set historic-properties new-property-id {
            owner: owner,
            designation-level: designation,
            registration-date: stacks-block-height,
            property-name: property-name,
            active: true
        })
        
        (var-set property-counter new-property-id)
        (var-set total-properties (+ (var-get total-properties) u1))
        
        (ok new-property-id)
    )
)

;; Update property owner
(define-public (transfer-property (property-id uint) (new-owner principal))
    (let
        (
            (property-data (unwrap! (map-get? historic-properties property-id) err-property-not-found))
        )
        (asserts! (is-eq tx-sender (get owner property-data)) err-unauthorized)
        (map-set historic-properties property-id (merge property-data { owner: new-owner }))
        (ok true)
    )
)

;; Reviewer Management

;; Register expert reviewer
(define-public (register-reviewer (reviewer principal) (specialization (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set reviewers reviewer {
            active: true,
            specialization: specialization,
            reviews-completed: u0
        })
        (ok true)
    )
)

;; Permit Application and Review

;; Apply for renovation permit
(define-public (apply-for-permit (property-id uint) (renovation-cost uint) (notes (string-ascii 200)))
    (let
        (
            (property-data (unwrap! (map-get? historic-properties property-id) err-property-not-found))
            (new-permit-id (+ (var-get permit-counter) u1))
        )
        (asserts! (is-eq tx-sender (get owner property-data)) err-unauthorized)
        (asserts! (> renovation-cost u0) err-invalid-status)
        
        (map-set renovation-permits new-permit-id {
            property-id: property-id,
            applicant: tx-sender,
            renovation-cost: renovation-cost,
            status: "pending",
            reviewer: none,
            reviewed-at: none,
            approved: false,
            permit-issued: false,
            applied-at: stacks-block-height,
            notes: notes
        })
        
        (var-set permit-counter new-permit-id)
        (var-set total-permits (+ (var-get total-permits) u1))
        
        (ok new-permit-id)
    )
)

;; Assign reviewer to permit
(define-public (assign-reviewer (permit-id uint) (reviewer principal))
    (let
        (
            (permit-data (unwrap! (map-get? renovation-permits permit-id) err-permit-not-found))
            (reviewer-data (unwrap! (map-get? reviewers reviewer) err-not-reviewer))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (get active reviewer-data) err-not-reviewer)
        (asserts! (is-eq (get status permit-data) "pending") err-invalid-status)
        
        (map-set renovation-permits permit-id (merge permit-data {
            reviewer: (some reviewer),
            status: "under-review"
        }))
        
        (ok true)
    )
)

;; Review permit application
(define-public (review-permit (permit-id uint) (approved bool) (review-notes (string-ascii 200)))
    (let
        (
            (permit-data (unwrap! (map-get? renovation-permits permit-id) err-permit-not-found))
            (reviewer-data (unwrap! (map-get? reviewers tx-sender) err-not-reviewer))
            (assigned-reviewer (unwrap! (get reviewer permit-data) err-not-reviewer))
        )
        (asserts! (is-eq tx-sender assigned-reviewer) err-unauthorized)
        (asserts! (is-eq (get status permit-data) "under-review") err-already-reviewed)
        
        (map-set renovation-permits permit-id (merge permit-data {
            status: (if approved "approved" "denied"),
            approved: approved,
            reviewed-at: (some stacks-block-height),
            notes: review-notes
        }))
        
        ;; Update reviewer stats
        (map-set reviewers tx-sender (merge reviewer-data {
            reviews-completed: (+ (get reviews-completed reviewer-data) u1)
        }))
        
        (ok approved)
    )
)

;; Issue permit
(define-public (issue-permit (permit-id uint))
    (let
        (
            (permit-data (unwrap! (map-get? renovation-permits permit-id) err-permit-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (get approved permit-data) err-invalid-status)
        (asserts! (not (get permit-issued permit-data)) err-invalid-status)
        
        (map-set renovation-permits permit-id (merge permit-data {
            permit-issued: true
        }))
        
        (ok true)
    )
)

;; Tax Credit Processing

;; Calculate and award tax credit
(define-public (award-tax-credit (permit-id uint))
    (let
        (
            (permit-data (unwrap! (map-get? renovation-permits permit-id) err-permit-not-found))
            (credit-amount (/ (* (get renovation-cost permit-data) (var-get tax-credit-rate)) u100))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (get permit-issued permit-data) err-invalid-status)
        
        (map-set tax-credits permit-id {
            permit-id: permit-id,
            credit-amount: credit-amount,
            awarded-at: stacks-block-height,
            claimed: false
        })
        
        (var-set total-tax-credits (+ (var-get total-tax-credits) credit-amount))
        
        (ok credit-amount)
    )
)

;; Claim tax credit
(define-public (claim-tax-credit (permit-id uint))
    (let
        (
            (permit-data (unwrap! (map-get? renovation-permits permit-id) err-permit-not-found))
            (credit-data (unwrap! (map-get? tax-credits permit-id) err-permit-not-found))
        )
        (asserts! (is-eq tx-sender (get applicant permit-data)) err-unauthorized)
        (asserts! (not (get claimed credit-data)) err-invalid-status)
        
        (map-set tax-credits permit-id (merge credit-data { claimed: true }))
        (ok (get credit-amount credit-data))
    )
)

;; Read-only Functions

;; Get property details
(define-read-only (get-property (property-id uint))
    (map-get? historic-properties property-id)
)

;; Get permit details
(define-read-only (get-permit (permit-id uint))
    (map-get? renovation-permits permit-id)
)

;; Get tax credit info
(define-read-only (get-tax-credit (permit-id uint))
    (map-get? tax-credits permit-id)
)

;; Get reviewer info
(define-read-only (get-reviewer-info (reviewer principal))
    (map-get? reviewers reviewer)
)

;; Get system statistics
(define-read-only (get-system-stats)
    {
        total-properties: (var-get total-properties),
        total-permits: (var-get total-permits),
        total-tax-credits: (var-get total-tax-credits),
        tax-credit-rate: (var-get tax-credit-rate)
    }
)

;; Administrative Functions

;; Update tax credit rate
(define-public (update-tax-credit-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rate u100) err-invalid-status)
        (var-set tax-credit-rate new-rate)
        (ok true)
    )
)

