;; Pet Insurance Processor Contract
;; Automates pet insurance claim processing with veterinary bill verification
;; Handles premium calculations based on breed, age, and health history
;; Processes pre-authorization for expensive treatments and surgeries

;; Error constants
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-insufficient-coverage (err u204))
(define-constant err-policy-expired (err u205))
(define-constant err-claim-denied (err u206))
(define-constant err-invalid-amount (err u207))

;; Contract owner
(define-constant contract-owner tx-sender)

;; Data structures
(define-map insurance-policies
    { policy-id: uint }
    {
        policy-holder: principal,
        pet-id: uint,
        policy-type: (string-ascii 30),
        premium-amount: uint,
        coverage-limit: uint,
        deductible: uint,
        start-date: uint,
        end-date: uint,
        policy-status: (string-ascii 20),
        claims-made: uint,
        total-payouts: uint
    }
)

(define-map insurance-claims
    { claim-id: uint }
    {
        policy-id: uint,
        claimant: principal,
        veterinarian: principal,
        treatment-type: (string-ascii 50),
        claim-amount: uint,
        submitted-date: uint,
        processed-date: uint,
        claim-status: (string-ascii 20),
        approved-amount: uint,
        denial-reason: (string-ascii 200),
        supporting-documents: (string-ascii 300)
    }
)

(define-map pre-authorizations
    { auth-id: uint }
    {
        policy-id: uint,
        pet-owner: principal,
        veterinarian: principal,
        procedure-type: (string-ascii 50),
        estimated-cost: uint,
        authorization-status: (string-ascii 20),
        approved-amount: uint,
        authorization-date: uint,
        expiry-date: uint,
        special-conditions: (string-ascii 200)
    }
)

(define-map premium-calculations
    { calculation-id: uint }
    {
        pet-id: uint,
        base-premium: uint,
        breed-factor: uint,
        age-factor: uint,
        health-factor: uint,
        location-factor: uint,
        final-premium: uint,
        calculation-date: uint,
        valid-until: uint
    }
)

(define-map multi-pet-policies
    { multi-policy-id: uint }
    {
        policy-holder: principal,
        primary-pet-id: uint,
        additional-pets: (list 5 uint),
        total-premium: uint,
        family-discount: uint,
        policy-start-date: uint,
        policy-end-date: uint,
        active-claims: uint
    }
)

(define-map dispute-resolutions
    { dispute-id: uint }
    {
        claim-id: uint,
        dispute-type: (string-ascii 30),
        disputant: principal,
        dispute-reason: (string-ascii 300),
        submitted-date: uint,
        resolution-status: (string-ascii 20),
        resolution-notes: (string-ascii 400),
        final-decision: (string-ascii 200),
        resolution-date: uint
    }
)

(define-map coverage-limits
    { coverage-id: uint }
    {
        policy-type: (string-ascii 30),
        annual-limit: uint,
        per-incident-limit: uint,
        lifetime-limit: uint,
        excluded-conditions: (string-ascii 200),
        waiting-period: uint,
        co-pay-percentage: uint
    }
)

;; Data counters
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-auth-id uint u1)
(define-data-var next-calculation-id uint u1)
(define-data-var next-multi-policy-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var next-coverage-id uint u1)

;; Policy management functions
(define-public (create-policy 
    (pet-id uint)
    (policy-type (string-ascii 30))
    (premium-amount uint)
    (coverage-limit uint)
    (deductible uint)
    (policy-duration uint))
    (let ((policy-id (var-get next-policy-id)))
        (map-set insurance-policies
            { policy-id: policy-id }
            {
                policy-holder: tx-sender,
                pet-id: pet-id,
                policy-type: policy-type,
                premium-amount: premium-amount,
                coverage-limit: coverage-limit,
                deductible: deductible,
                start-date: block-height,
                end-date: (+ block-height policy-duration),
                policy-status: "active",
                claims-made: u0,
                total-payouts: u0
            }
        )
        (var-set next-policy-id (+ policy-id u1))
        (ok policy-id)
    )
)

;; Claims processing functions
(define-public (submit-claim 
    (policy-id uint)
    (veterinarian principal)
    (treatment-type (string-ascii 50))
    (claim-amount uint)
    (supporting-documents (string-ascii 300)))
    (let ((claim-id (var-get next-claim-id)))
        (match (map-get? insurance-policies { policy-id: policy-id })
            policy (if (and (is-eq tx-sender (get policy-holder policy))
                           (is-eq (get policy-status policy) "active")
                           (< block-height (get end-date policy)))
                (begin
                    (map-set insurance-claims
                        { claim-id: claim-id }
                        {
                            policy-id: policy-id,
                            claimant: tx-sender,
                            veterinarian: veterinarian,
                            treatment-type: treatment-type,
                            claim-amount: claim-amount,
                            submitted-date: block-height,
                            processed-date: u0,
                            claim-status: "pending",
                            approved-amount: u0,
                            denial-reason: "",
                            supporting-documents: supporting-documents
                        }
                    )
                    (var-set next-claim-id (+ claim-id u1))
                    (ok claim-id)
                )
                err-unauthorized
            )
            err-not-found
        )
    )
)

(define-public (process-claim 
    (claim-id uint)
    (approved-amount uint)
    (claim-status (string-ascii 20))
    (denial-reason (string-ascii 200)))
    (match (map-get? insurance-claims { claim-id: claim-id })
        claim (if (is-eq tx-sender contract-owner)
            (begin
                (map-set insurance-claims
                    { claim-id: claim-id }
                    (merge claim {
                        processed-date: block-height,
                        claim-status: claim-status,
                        approved-amount: approved-amount,
                        denial-reason: denial-reason
                    })
                )
                (update-policy-claims (get policy-id claim) approved-amount)
            )
            err-unauthorized
        )
        err-not-found
    )
)

(define-private (update-policy-claims (policy-id uint) (payout-amount uint))
    (match (map-get? insurance-policies { policy-id: policy-id })
        policy (begin
            (map-set insurance-policies
                { policy-id: policy-id }
                (merge policy {
                    claims-made: (+ (get claims-made policy) u1),
                    total-payouts: (+ (get total-payouts policy) payout-amount)
                })
            )
            (ok true)
        )
        err-not-found
    )
)

;; Pre-authorization functions
(define-public (request-pre-authorization 
    (policy-id uint)
    (veterinarian principal)
    (procedure-type (string-ascii 50))
    (estimated-cost uint)
    (expiry-days uint))
    (let ((auth-id (var-get next-auth-id)))
        (match (map-get? insurance-policies { policy-id: policy-id })
            policy (if (is-eq tx-sender (get policy-holder policy))
                (begin
                    (map-set pre-authorizations
                        { auth-id: auth-id }
                        {
                            policy-id: policy-id,
                            pet-owner: tx-sender,
                            veterinarian: veterinarian,
                            procedure-type: procedure-type,
                            estimated-cost: estimated-cost,
                            authorization-status: "pending",
                            approved-amount: u0,
                            authorization-date: block-height,
                            expiry-date: (+ block-height expiry-days),
                            special-conditions: ""
                        }
                    )
                    (var-set next-auth-id (+ auth-id u1))
                    (ok auth-id)
                )
                err-unauthorized
            )
            err-not-found
        )
    )
)

(define-public (approve-pre-authorization 
    (auth-id uint)
    (approved-amount uint)
    (special-conditions (string-ascii 200)))
    (match (map-get? pre-authorizations { auth-id: auth-id })
        auth (if (is-eq tx-sender contract-owner)
            (begin
                (map-set pre-authorizations
                    { auth-id: auth-id }
                    (merge auth {
                        authorization-status: "approved",
                        approved-amount: approved-amount,
                        special-conditions: special-conditions
                    })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)

;; Premium calculation functions
(define-public (calculate-premium 
    (pet-id uint)
    (base-premium uint)
    (breed-factor uint)
    (age-factor uint)
    (health-factor uint)
    (location-factor uint))
    (let 
        (
            (calculation-id (var-get next-calculation-id))
            (premium-calc (/ (* base-premium (+ breed-factor age-factor health-factor location-factor)) u100))
        )
        (map-set premium-calculations
            { calculation-id: calculation-id }
            {
                pet-id: pet-id,
                base-premium: base-premium,
                breed-factor: breed-factor,
                age-factor: age-factor,
                health-factor: health-factor,
                location-factor: location-factor,
                final-premium: premium-calc,
                calculation-date: block-height,
                valid-until: (+ block-height u8760) ;; Valid for 1 year
            }
        )
        (var-set next-calculation-id (+ calculation-id u1))
        (ok premium-calc)
    )
)

;; Multi-pet policy functions
(define-public (create-multi-pet-policy 
    (primary-pet-id uint)
    (additional-pets (list 5 uint))
    (total-premium uint)
    (family-discount uint)
    (policy-duration uint))
    (let ((multi-policy-id (var-get next-multi-policy-id)))
        (map-set multi-pet-policies
            { multi-policy-id: multi-policy-id }
            {
                policy-holder: tx-sender,
                primary-pet-id: primary-pet-id,
                additional-pets: additional-pets,
                total-premium: total-premium,
                family-discount: family-discount,
                policy-start-date: block-height,
                policy-end-date: (+ block-height policy-duration),
                active-claims: u0
            }
        )
        (var-set next-multi-policy-id (+ multi-policy-id u1))
        (ok multi-policy-id)
    )
)

;; Dispute resolution functions
(define-public (file-dispute 
    (claim-id uint)
    (dispute-type (string-ascii 30))
    (dispute-reason (string-ascii 300)))
    (let ((dispute-id (var-get next-dispute-id)))
        (match (map-get? insurance-claims { claim-id: claim-id })
            claim (if (is-eq tx-sender (get claimant claim))
                (begin
                    (map-set dispute-resolutions
                        { dispute-id: dispute-id }
                        {
                            claim-id: claim-id,
                            dispute-type: dispute-type,
                            disputant: tx-sender,
                            dispute-reason: dispute-reason,
                            submitted-date: block-height,
                            resolution-status: "pending",
                            resolution-notes: "",
                            final-decision: "",
                            resolution-date: u0
                        }
                    )
                    (var-set next-dispute-id (+ dispute-id u1))
                    (ok dispute-id)
                )
                err-unauthorized
            )
            err-not-found
        )
    )
)

(define-public (resolve-dispute 
    (dispute-id uint)
    (resolution-notes (string-ascii 400))
    (final-decision (string-ascii 200)))
    (match (map-get? dispute-resolutions { dispute-id: dispute-id })
        dispute (if (is-eq tx-sender contract-owner)
            (begin
                (map-set dispute-resolutions
                    { dispute-id: dispute-id }
                    (merge dispute {
                        resolution-status: "resolved",
                        resolution-notes: resolution-notes,
                        final-decision: final-decision,
                        resolution-date: block-height
                    })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)

;; Coverage management functions
(define-public (define-coverage-limits 
    (policy-type (string-ascii 30))
    (annual-limit uint)
    (per-incident-limit uint)
    (lifetime-limit uint)
    (excluded-conditions (string-ascii 200))
    (waiting-period uint)
    (co-pay-percentage uint))
    (let ((coverage-id (var-get next-coverage-id)))
        (if (is-eq tx-sender contract-owner)
            (begin
                (map-set coverage-limits
                    { coverage-id: coverage-id }
                    {
                        policy-type: policy-type,
                        annual-limit: annual-limit,
                        per-incident-limit: per-incident-limit,
                        lifetime-limit: lifetime-limit,
                        excluded-conditions: excluded-conditions,
                        waiting-period: waiting-period,
                        co-pay-percentage: co-pay-percentage
                    }
                )
                (var-set next-coverage-id (+ coverage-id u1))
                (ok coverage-id)
            )
            err-unauthorized
        )
    )
)

;; Read-only functions
(define-read-only (get-policy (policy-id uint))
    (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
    (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (get-pre-authorization (auth-id uint))
    (map-get? pre-authorizations { auth-id: auth-id })
)

(define-read-only (get-premium-calculation (calculation-id uint))
    (map-get? premium-calculations { calculation-id: calculation-id })
)

(define-read-only (get-multi-pet-policy (multi-policy-id uint))
    (map-get? multi-pet-policies { multi-policy-id: multi-policy-id })
)

(define-read-only (get-dispute (dispute-id uint))
    (map-get? dispute-resolutions { dispute-id: dispute-id })
)

(define-read-only (get-coverage-limits (coverage-id uint))
    (map-get? coverage-limits { coverage-id: coverage-id })
)

;; Policy management functions
(define-public (renew-policy (policy-id uint) (new-premium uint) (renewal-duration uint))
    (match (map-get? insurance-policies { policy-id: policy-id })
        policy (if (is-eq tx-sender (get policy-holder policy))
            (begin
                (map-set insurance-policies
                    { policy-id: policy-id }
                    (merge policy {
                        premium-amount: new-premium,
                        end-date: (+ (get end-date policy) renewal-duration),
                        policy-status: "active"
                    })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)

(define-public (cancel-policy (policy-id uint))
    (match (map-get? insurance-policies { policy-id: policy-id })
        policy (if (is-eq tx-sender (get policy-holder policy))
            (begin
                (map-set insurance-policies
                    { policy-id: policy-id }
                    (merge policy { policy-status: "cancelled" })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)
