;; Pet Health Records Manager Contract
;; Manages comprehensive pet health records with vaccination tracking and medical history
;; Handles veterinarian credential verification and clinic network management
;; Provides telemedicine consultation scheduling and secure communication

;; Error constants
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-date (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-appointment-conflict (err u106))
(define-constant err-insufficient-credentials (err u107))

;; Contract owner
(define-constant contract-owner tx-sender)

;; Data structures
(define-map pets
    { pet-id: uint }
    {
        owner: principal,
        name: (string-ascii 50),
        species: (string-ascii 20),
        breed: (string-ascii 50),
        birth-date: uint,
        weight: uint,
        gender: (string-ascii 10),
        microchip-id: (string-ascii 30),
        registration-date: uint,
        is-active: bool
    }
)

(define-map health-records
    { record-id: uint }
    {
        pet-id: uint,
        veterinarian: principal,
        record-type: (string-ascii 30),
        diagnosis: (string-ascii 200),
        treatment: (string-ascii 200),
        medications: (string-ascii 150),
        visit-date: uint,
        next-visit-date: uint,
        notes: (string-ascii 300),
        record-status: (string-ascii 20)
    }
)

(define-map vaccinations
    { vaccination-id: uint }
    {
        pet-id: uint,
        vaccine-type: (string-ascii 50),
        vaccine-name: (string-ascii 50),
        administered-by: principal,
        vaccination-date: uint,
        expiry-date: uint,
        batch-number: (string-ascii 30),
        clinic-location: (string-ascii 100),
        next-due-date: uint
    }
)

(define-map veterinarians
    { vet-id: uint }
    {
        veterinarian: principal,
        license-number: (string-ascii 30),
        specialty: (string-ascii 50),
        clinic-name: (string-ascii 100),
        certification-date: uint,
        certification-expiry: uint,
        verification-status: (string-ascii 20),
        rating: uint,
        is-emergency-available: bool
    }
)

(define-map telemedicine-consultations
    { consultation-id: uint }
    {
        pet-id: uint,
        veterinarian: principal,
        pet-owner: principal,
        scheduled-time: uint,
        consultation-type: (string-ascii 30),
        symptoms-description: (string-ascii 300),
        status: (string-ascii 20),
        consultation-notes: (string-ascii 400),
        prescribed-treatment: (string-ascii 200),
        follow-up-required: bool
    }
)

(define-map prescriptions
    { prescription-id: uint }
    {
        pet-id: uint,
        veterinarian: principal,
        medication-name: (string-ascii 50),
        dosage: (string-ascii 30),
        frequency: (string-ascii 30),
        duration: uint,
        prescribed-date: uint,
        pharmacy: (string-ascii 100),
        refills-remaining: uint,
        special-instructions: (string-ascii 200)
    }
)

(define-map emergency-contacts
    { contact-id: uint }
    {
        pet-id: uint,
        contact-type: (string-ascii 20),
        veterinarian: principal,
        clinic-name: (string-ascii 100),
        phone-number: (string-ascii 20),
        availability-hours: (string-ascii 50),
        emergency-priority: uint,
        last-contacted: uint
    }
)

;; Data counters
(define-data-var next-pet-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var next-vaccination-id uint u1)
(define-data-var next-vet-id uint u1)
(define-data-var next-consultation-id uint u1)
(define-data-var next-prescription-id uint u1)
(define-data-var next-contact-id uint u1)

;; Pet registration functions
(define-public (register-pet 
    (name (string-ascii 50))
    (species (string-ascii 20))
    (breed (string-ascii 50))
    (birth-date uint)
    (weight uint)
    (gender (string-ascii 10))
    (microchip-id (string-ascii 30)))
    (let ((pet-id (var-get next-pet-id)))
        (map-set pets
            { pet-id: pet-id }
            {
                owner: tx-sender,
                name: name,
                species: species,
                breed: breed,
                birth-date: birth-date,
                weight: weight,
                gender: gender,
                microchip-id: microchip-id,
                registration-date: block-height,
                is-active: true
            }
        )
        (var-set next-pet-id (+ pet-id u1))
        (ok pet-id)
    )
)

;; Health record management
(define-public (add-health-record 
    (pet-id uint)
    (record-type (string-ascii 30))
    (diagnosis (string-ascii 200))
    (treatment (string-ascii 200))
    (medications (string-ascii 150))
    (next-visit-date uint)
    (notes (string-ascii 300)))
    (let ((record-id (var-get next-record-id)))
        (match (map-get? pets { pet-id: pet-id })
            pet (if (is-eq tx-sender (get owner pet))
                (begin
                    (map-set health-records
                        { record-id: record-id }
                        {
                            pet-id: pet-id,
                            veterinarian: tx-sender,
                            record-type: record-type,
                            diagnosis: diagnosis,
                            treatment: treatment,
                            medications: medications,
                            visit-date: block-height,
                            next-visit-date: next-visit-date,
                            notes: notes,
                            record-status: "active"
                        }
                    )
                    (var-set next-record-id (+ record-id u1))
                    (ok record-id)
                )
                err-unauthorized
            )
            err-not-found
        )
    )
)

;; Vaccination management
(define-public (add-vaccination 
    (pet-id uint)
    (vaccine-type (string-ascii 50))
    (vaccine-name (string-ascii 50))
    (vaccination-date uint)
    (expiry-date uint)
    (batch-number (string-ascii 30))
    (clinic-location (string-ascii 100))
    (next-due-date uint))
    (let ((vaccination-id (var-get next-vaccination-id)))
        (match (map-get? pets { pet-id: pet-id })
            pet (begin
                (map-set vaccinations
                    { vaccination-id: vaccination-id }
                    {
                        pet-id: pet-id,
                        vaccine-type: vaccine-type,
                        vaccine-name: vaccine-name,
                        administered-by: tx-sender,
                        vaccination-date: vaccination-date,
                        expiry-date: expiry-date,
                        batch-number: batch-number,
                        clinic-location: clinic-location,
                        next-due-date: next-due-date
                    }
                )
                (var-set next-vaccination-id (+ vaccination-id u1))
                (ok vaccination-id)
            )
            err-not-found
        )
    )
)

;; Veterinarian credential management
(define-public (register-veterinarian 
    (license-number (string-ascii 30))
    (specialty (string-ascii 50))
    (clinic-name (string-ascii 100))
    (certification-date uint)
    (certification-expiry uint)
    (is-emergency-available bool))
    (let ((vet-id (var-get next-vet-id)))
        (map-set veterinarians
            { vet-id: vet-id }
            {
                veterinarian: tx-sender,
                license-number: license-number,
                specialty: specialty,
                clinic-name: clinic-name,
                certification-date: certification-date,
                certification-expiry: certification-expiry,
                verification-status: "pending",
                rating: u50,
                is-emergency-available: is-emergency-available
            }
        )
        (var-set next-vet-id (+ vet-id u1))
        (ok vet-id)
    )
)

(define-public (verify-veterinarian (vet-id uint))
    (match (map-get? veterinarians { vet-id: vet-id })
        vet (if (is-eq tx-sender contract-owner)
            (begin
                (map-set veterinarians
                    { vet-id: vet-id }
                    (merge vet { verification-status: "verified" })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)

;; Telemedicine consultation management
(define-public (schedule-consultation 
    (pet-id uint)
    (veterinarian principal)
    (scheduled-time uint)
    (consultation-type (string-ascii 30))
    (symptoms-description (string-ascii 300)))
    (let ((consultation-id (var-get next-consultation-id)))
        (match (map-get? pets { pet-id: pet-id })
            pet (if (is-eq tx-sender (get owner pet))
                (begin
                    (map-set telemedicine-consultations
                        { consultation-id: consultation-id }
                        {
                            pet-id: pet-id,
                            veterinarian: veterinarian,
                            pet-owner: tx-sender,
                            scheduled-time: scheduled-time,
                            consultation-type: consultation-type,
                            symptoms-description: symptoms-description,
                            status: "scheduled",
                            consultation-notes: "",
                            prescribed-treatment: "",
                            follow-up-required: false
                        }
                    )
                    (var-set next-consultation-id (+ consultation-id u1))
                    (ok consultation-id)
                )
                err-unauthorized
            )
            err-not-found
        )
    )
)

(define-public (complete-consultation 
    (consultation-id uint)
    (consultation-notes (string-ascii 400))
    (prescribed-treatment (string-ascii 200))
    (follow-up-required bool))
    (match (map-get? telemedicine-consultations { consultation-id: consultation-id })
        consultation (if (is-eq tx-sender (get veterinarian consultation))
            (begin
                (map-set telemedicine-consultations
                    { consultation-id: consultation-id }
                    (merge consultation {
                        status: "completed",
                        consultation-notes: consultation-notes,
                        prescribed-treatment: prescribed-treatment,
                        follow-up-required: follow-up-required
                    })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)

;; Prescription management
(define-public (create-prescription 
    (pet-id uint)
    (medication-name (string-ascii 50))
    (dosage (string-ascii 30))
    (frequency (string-ascii 30))
    (duration uint)
    (pharmacy (string-ascii 100))
    (refills-remaining uint)
    (special-instructions (string-ascii 200)))
    (let ((prescription-id (var-get next-prescription-id)))
        (map-set prescriptions
            { prescription-id: prescription-id }
            {
                pet-id: pet-id,
                veterinarian: tx-sender,
                medication-name: medication-name,
                dosage: dosage,
                frequency: frequency,
                duration: duration,
                prescribed-date: block-height,
                pharmacy: pharmacy,
                refills-remaining: refills-remaining,
                special-instructions: special-instructions
            }
        )
        (var-set next-prescription-id (+ prescription-id u1))
        (ok prescription-id)
    )
)

;; Emergency contact management
(define-public (add-emergency-contact 
    (pet-id uint)
    (contact-type (string-ascii 20))
    (veterinarian principal)
    (clinic-name (string-ascii 100))
    (phone-number (string-ascii 20))
    (availability-hours (string-ascii 50))
    (emergency-priority uint))
    (let ((contact-id (var-get next-contact-id)))
        (match (map-get? pets { pet-id: pet-id })
            pet (if (is-eq tx-sender (get owner pet))
                (begin
                    (map-set emergency-contacts
                        { contact-id: contact-id }
                        {
                            pet-id: pet-id,
                            contact-type: contact-type,
                            veterinarian: veterinarian,
                            clinic-name: clinic-name,
                            phone-number: phone-number,
                            availability-hours: availability-hours,
                            emergency-priority: emergency-priority,
                            last-contacted: u0
                        }
                    )
                    (var-set next-contact-id (+ contact-id u1))
                    (ok contact-id)
                )
                err-unauthorized
            )
            err-not-found
        )
    )
)

;; Read-only functions
(define-read-only (get-pet (pet-id uint))
    (map-get? pets { pet-id: pet-id })
)

(define-read-only (get-health-record (record-id uint))
    (map-get? health-records { record-id: record-id })
)

(define-read-only (get-vaccination (vaccination-id uint))
    (map-get? vaccinations { vaccination-id: vaccination-id })
)

(define-read-only (get-veterinarian (vet-id uint))
    (map-get? veterinarians { vet-id: vet-id })
)

(define-read-only (get-consultation (consultation-id uint))
    (map-get? telemedicine-consultations { consultation-id: consultation-id })
)

(define-read-only (get-prescription (prescription-id uint))
    (map-get? prescriptions { prescription-id: prescription-id })
)

(define-read-only (get-emergency-contact (contact-id uint))
    (map-get? emergency-contacts { contact-id: contact-id })
)

;; Update functions
(define-public (update-pet-weight (pet-id uint) (new-weight uint))
    (match (map-get? pets { pet-id: pet-id })
        pet (if (is-eq tx-sender (get owner pet))
            (begin
                (map-set pets
                    { pet-id: pet-id }
                    (merge pet { weight: new-weight })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)

(define-public (update-veterinarian-rating (vet-id uint) (new-rating uint))
    (match (map-get? veterinarians { vet-id: vet-id })
        vet (if (< new-rating u101)
            (begin
                (map-set veterinarians
                    { vet-id: vet-id }
                    (merge vet { rating: new-rating })
                )
                (ok true)
            )
            err-invalid-status
        )
        err-not-found
    )
)

(define-public (transfer-pet-ownership (pet-id uint) (new-owner principal))
    (match (map-get? pets { pet-id: pet-id })
        pet (if (is-eq tx-sender (get owner pet))
            (begin
                (map-set pets
                    { pet-id: pet-id }
                    (merge pet { owner: new-owner })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)
