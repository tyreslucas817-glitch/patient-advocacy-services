;; Patient Advocacy Services Smart Contract
;; A comprehensive platform for patient advocacy, rights protection,
;; healthcare navigation, dispute resolution, and care coordination
;; to ensure patients receive equitable, quality healthcare.

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-CASE-CLOSED (err u104))
(define-constant ERR-INSUFFICIENT-PERMISSIONS (err u105))
(define-constant ERR-RESOURCE-UNAVAILABLE (err u106))
(define-constant ERR-DEADLINE-PASSED (err u107))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Case priority levels
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-URGENT u4)

;; Case status
(define-constant STATUS-OPEN u1)
(define-constant STATUS-IN-PROGRESS u2)
(define-constant STATUS-RESOLVED u3)
(define-constant STATUS-CLOSED u4)

;; Advocacy categories
(define-constant CATEGORY-BILLING u1)
(define-constant CATEGORY-ACCESS u2)
(define-constant CATEGORY-QUALITY u3)
(define-constant CATEGORY-RIGHTS u4)
(define-constant CATEGORY-INSURANCE u5)

;; Data structures
(define-map patient-profiles
  { patient-id: uint }
  {
    patient-principal: principal,
    patient-name: (string-ascii 100),
    date-of-birth: uint,
    contact-info: (string-ascii 200),
    insurance-info: (string-ascii 100),
    medical-conditions: (string-ascii 300),
    preferred-language: (string-ascii 20),
    accessibility-needs: (string-ascii 200),
    emergency-contact: (string-ascii 150)
  }
)

(define-map patient-advocates
  { advocate-id: uint }
  {
    advocate-principal: principal,
    advocate-name: (string-ascii 100),
    license-number: (string-ascii 50),
    specializations: (string-ascii 200),
    experience-years: uint,
    contact-info: (string-ascii 150),
    availability-status: bool,
    case-load: uint,
    success-rate: uint,
    languages-spoken: (string-ascii 100)
  }
)

(define-map advocacy-cases
  { case-id: uint }
  {
    patient-id: uint,
    advocate-id: uint,
    case-category: uint,
    priority-level: uint,
    case-status: uint,
    case-title: (string-ascii 100),
    case-description: (string-ascii 500),
    filed-date: uint,
    deadline-date: uint,
    resolution-date: uint,
    outcome-summary: (string-ascii 300)
  }
)

(define-map case-activities
  { activity-id: uint }
  {
    case-id: uint,
    advocate-id: uint,
    activity-date: uint,
    activity-type: (string-ascii 50),
    activity-description: (string-ascii 400),
    documents-attached: bool,
    follow-up-required: bool,
    follow-up-date: uint
  }
)

(define-map healthcare-providers
  { provider-id: uint }
  {
    provider-name: (string-ascii 100),
    provider-type: (string-ascii 50),
    address: (string-ascii 200),
    contact-info: (string-ascii 150),
    accreditation: (string-ascii 100),
    services-offered: (string-ascii 300),
    patient-satisfaction: uint,
    active-status: bool
  }
)

(define-map dispute-resolutions
  { dispute-id: uint }
  {
    case-id: uint,
    provider-id: uint,
    dispute-type: (string-ascii 50),
    dispute-description: (string-ascii 400),
    resolution-method: (string-ascii 50),
    mediator-assigned: uint,
    resolution-date: uint,
    outcome: (string-ascii 300),
    satisfaction-rating: uint
  }
)

(define-map resource-library
  { resource-id: uint }
  {
    resource-title: (string-ascii 100),
    resource-type: (string-ascii 50),
    category: (string-ascii 50),
    description: (string-ascii 300),
    content-url: (string-ascii 200),
    language: (string-ascii 20),
    accessibility-features: (string-ascii 100),
    last-updated: uint
  }
)

(define-map care-coordination
  { coordination-id: uint }
  {
    patient-id: uint,
    advocate-id: uint,
    primary-provider: uint,
    specialist-providers: (string-ascii 200),
    care-plan: (string-ascii 400),
    appointment-schedule: (string-ascii 300),
    medication-management: (string-ascii 200),
    communication-log: (string-ascii 500)
  }
)

;; Counter variables
(define-data-var next-patient-id uint u1)
(define-data-var next-advocate-id uint u1)
(define-data-var next-case-id uint u1)
(define-data-var next-activity-id uint u1)
(define-data-var next-provider-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-coordination-id uint u1)

;; Administrative functions
(define-public (register-patient
    (patient-name (string-ascii 100))
    (date-of-birth uint)
    (contact-info (string-ascii 200))
    (insurance-info (string-ascii 100))
    (medical-conditions (string-ascii 300))
    (preferred-language (string-ascii 20))
    (accessibility-needs (string-ascii 200))
    (emergency-contact (string-ascii 150)))
  (let ((patient-id (var-get next-patient-id)))
    (asserts! (> (len patient-name) u0) ERR-INVALID-INPUT)
    (asserts! (> date-of-birth u0) ERR-INVALID-INPUT)
    (map-set patient-profiles
      { patient-id: patient-id }
      {
        patient-principal: tx-sender,
        patient-name: patient-name,
        date-of-birth: date-of-birth,
        contact-info: contact-info,
        insurance-info: insurance-info,
        medical-conditions: medical-conditions,
        preferred-language: preferred-language,
        accessibility-needs: accessibility-needs,
        emergency-contact: emergency-contact
      })
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)))

(define-public (register-advocate
    (advocate-name (string-ascii 100))
    (license-number (string-ascii 50))
    (specializations (string-ascii 200))
    (experience-years uint)
    (contact-info (string-ascii 150))
    (languages-spoken (string-ascii 100)))
  (let ((advocate-id (var-get next-advocate-id)))
    (asserts! (> (len advocate-name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len license-number) u0) ERR-INVALID-INPUT)
    (map-set patient-advocates
      { advocate-id: advocate-id }
      {
        advocate-principal: tx-sender,
        advocate-name: advocate-name,
        license-number: license-number,
        specializations: specializations,
        experience-years: experience-years,
        contact-info: contact-info,
        availability-status: true,
        case-load: u0,
        success-rate: u100,
        languages-spoken: languages-spoken
      })
    (var-set next-advocate-id (+ advocate-id u1))
    (ok advocate-id)))

(define-public (create-advocacy-case
    (patient-id uint)
    (advocate-id uint)
    (case-category uint)
    (priority-level uint)
    (case-title (string-ascii 100))
    (case-description (string-ascii 500))
    (deadline-date uint))
  (let ((case-id (var-get next-case-id)))
    (asserts! (is-some (map-get? patient-profiles { patient-id: patient-id })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? patient-advocates { advocate-id: advocate-id })) ERR-NOT-FOUND)
    (asserts! (and (>= case-category u1) (<= case-category u5)) ERR-INVALID-INPUT)
    (asserts! (and (>= priority-level u1) (<= priority-level u4)) ERR-INVALID-INPUT)
    (map-set advocacy-cases
      { case-id: case-id }
      {
        patient-id: patient-id,
        advocate-id: advocate-id,
        case-category: case-category,
        priority-level: priority-level,
        case-status: STATUS-OPEN,
        case-title: case-title,
        case-description: case-description,
        filed-date: stacks-block-height,
        deadline-date: deadline-date,
        resolution-date: u0,
        outcome-summary: ""
      })
    ;; Update advocate case load
    (match (map-get? patient-advocates { advocate-id: advocate-id })
      advocate-data
      (map-set patient-advocates
        { advocate-id: advocate-id }
        (merge advocate-data {
          case-load: (+ (get case-load advocate-data) u1)
        }))
      false)
    (var-set next-case-id (+ case-id u1))
    (ok case-id)))

(define-public (add-case-activity
    (case-id uint)
    (activity-type (string-ascii 50))
    (activity-description (string-ascii 400))
    (documents-attached bool)
    (follow-up-required bool)
    (follow-up-date uint))
  (let ((activity-id (var-get next-activity-id)))
    (match (map-get? advocacy-cases { case-id: case-id })
      case-data
      (begin
        (asserts! (not (is-eq (get case-status case-data) STATUS-CLOSED)) ERR-CASE-CLOSED)
        (map-set case-activities
          { activity-id: activity-id }
          {
            case-id: case-id,
            advocate-id: (get advocate-id case-data),
            activity-date: stacks-block-height,
            activity-type: activity-type,
            activity-description: activity-description,
            documents-attached: documents-attached,
            follow-up-required: follow-up-required,
            follow-up-date: follow-up-date
          })
        (var-set next-activity-id (+ activity-id u1))
        (ok activity-id))
      ERR-NOT-FOUND)))

(define-public (register-healthcare-provider
    (provider-name (string-ascii 100))
    (provider-type (string-ascii 50))
    (address (string-ascii 200))
    (contact-info (string-ascii 150))
    (accreditation (string-ascii 100))
    (services-offered (string-ascii 300)))
  (let ((provider-id (var-get next-provider-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len provider-name) u0) ERR-INVALID-INPUT)
    (map-set healthcare-providers
      { provider-id: provider-id }
      {
        provider-name: provider-name,
        provider-type: provider-type,
        address: address,
        contact-info: contact-info,
        accreditation: accreditation,
        services-offered: services-offered,
        patient-satisfaction: u5,
        active-status: true
      })
    (var-set next-provider-id (+ provider-id u1))
    (ok provider-id)))

(define-public (create-dispute-resolution
    (case-id uint)
    (provider-id uint)
    (dispute-type (string-ascii 50))
    (dispute-description (string-ascii 400))
    (resolution-method (string-ascii 50))
    (mediator-assigned uint))
  (let ((dispute-id (var-get next-dispute-id)))
    (asserts! (is-some (map-get? advocacy-cases { case-id: case-id })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? healthcare-providers { provider-id: provider-id })) ERR-NOT-FOUND)
    (map-set dispute-resolutions
      { dispute-id: dispute-id }
      {
        case-id: case-id,
        provider-id: provider-id,
        dispute-type: dispute-type,
        dispute-description: dispute-description,
        resolution-method: resolution-method,
        mediator-assigned: mediator-assigned,
        resolution-date: u0,
        outcome: "",
        satisfaction-rating: u0
      })
    (var-set next-dispute-id (+ dispute-id u1))
    (ok dispute-id)))

(define-public (close-advocacy-case
    (case-id uint)
    (outcome-summary (string-ascii 300)))
  (match (map-get? advocacy-cases { case-id: case-id })
    case-data
    (begin
      (asserts! (not (is-eq (get case-status case-data) STATUS-CLOSED)) ERR-CASE-CLOSED)
      (map-set advocacy-cases
        { case-id: case-id }
        (merge case-data {
          case-status: STATUS-CLOSED,
          resolution-date: stacks-block-height,
          outcome-summary: outcome-summary
        }))
      ;; Update advocate case load
      (match (map-get? patient-advocates { advocate-id: (get advocate-id case-data) })
        advocate-data
        (map-set patient-advocates
          { advocate-id: (get advocate-id case-data) }
          (merge advocate-data {
            case-load: (if (> (get case-load advocate-data) u0)
                        (- (get case-load advocate-data) u1)
                        u0)
          }))
        false)
      (ok true))
    ERR-NOT-FOUND))

(define-public (add-resource
    (resource-title (string-ascii 100))
    (resource-type (string-ascii 50))
    (category (string-ascii 50))
    (description (string-ascii 300))
    (content-url (string-ascii 200))
    (language (string-ascii 20))
    (accessibility-features (string-ascii 100)))
  (let ((resource-id (var-get next-resource-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len resource-title) u0) ERR-INVALID-INPUT)
    (map-set resource-library
      { resource-id: resource-id }
      {
        resource-title: resource-title,
        resource-type: resource-type,
        category: category,
        description: description,
        content-url: content-url,
        language: language,
        accessibility-features: accessibility-features,
        last-updated: stacks-block-height
      })
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)))

;; Read-only functions
(define-read-only (get-patient-profile (patient-id uint))
  (map-get? patient-profiles { patient-id: patient-id }))

(define-read-only (get-advocate-info (advocate-id uint))
  (map-get? patient-advocates { advocate-id: advocate-id }))

(define-read-only (get-advocacy-case (case-id uint))
  (map-get? advocacy-cases { case-id: case-id }))

(define-read-only (get-case-activity (activity-id uint))
  (map-get? case-activities { activity-id: activity-id }))

(define-read-only (get-healthcare-provider (provider-id uint))
  (map-get? healthcare-providers { provider-id: provider-id }))

(define-read-only (get-dispute-resolution (dispute-id uint))
  (map-get? dispute-resolutions { dispute-id: dispute-id }))

(define-read-only (get-resource (resource-id uint))
  (map-get? resource-library { resource-id: resource-id }))

(define-read-only (get-care-coordination (coordination-id uint))
  (map-get? care-coordination { coordination-id: coordination-id }))

(define-read-only (get-next-patient-id)
  (var-get next-patient-id))

(define-read-only (get-next-case-id)
  (var-get next-case-id))

(define-read-only (get-contract-owner)
  CONTRACT-OWNER)
