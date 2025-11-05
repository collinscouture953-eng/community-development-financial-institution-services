(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-insufficient-funds (err u104))

(define-map cdfi-institutions principal
  {
    institution-name: (string-ascii 100),
    mission-focus: (string-ascii 200),
    total-loans: uint,
    total-investments: uint,
    active: bool
  }
)

(define-map business-loans uint
  {
    borrower: principal,
    cdfi: principal,
    loan-amount: uint,
    purpose: (string-ascii 100),
    approved: bool,
    disbursed: bool,
    origination-block: uint
  }
)

(define-map affordable-housing-projects uint
  {
    developer: principal,
    cdfi: principal,
    financing-amount: uint,
    units-count: uint,
    location: (string-ascii 100),
    approved: bool,
    project-block: uint
  }
)

(define-map impact-metrics uint
  {
    cdfi: principal,
    jobs-created: uint,
    families-housed: uint,
    businesses-supported: uint,
    reporting-block: uint
  }
)

(define-data-var loan-nonce uint u0)
(define-data-var project-nonce uint u0)
(define-data-var metric-nonce uint u0)

(define-read-only (get-institution (cdfi principal))
  (map-get? cdfi-institutions cdfi)
)

(define-read-only (get-loan (loan-id uint))
  (map-get? business-loans loan-id)
)

(define-read-only (get-project (project-id uint))
  (map-get? affordable-housing-projects project-id)
)

(define-read-only (get-impact (metric-id uint))
  (map-get? impact-metrics metric-id)
)

(define-public (register-cdfi (institution-name (string-ascii 100)) (mission-focus (string-ascii 200)))
  (let ((cdfi tx-sender))
    (asserts! (is-none (map-get? cdfi-institutions cdfi)) err-already-exists)
    (ok (map-set cdfi-institutions cdfi
      {
        institution-name: institution-name,
        mission-focus: mission-focus,
        total-loans: u0,
        total-investments: u0,
        active: true
      }
    ))
  )
)

(define-public (apply-for-loan (cdfi principal) (loan-amount uint) (purpose (string-ascii 100)))
  (let
    (
      (borrower tx-sender)
      (loan-id (+ (var-get loan-nonce) u1))
      (cdfi-data (unwrap! (map-get? cdfi-institutions cdfi) err-not-found))
    )
    (asserts! (get active cdfi-data) err-unauthorized)
    (map-set business-loans loan-id
      {
        borrower: borrower,
        cdfi: cdfi,
        loan-amount: loan-amount,
        purpose: purpose,
        approved: false,
        disbursed: false,
        origination-block: stacks-block-height
      }
    )
    (var-set loan-nonce loan-id)
    (ok loan-id)
  )
)

(define-public (approve-loan (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? business-loans loan-id) err-not-found))
      (cdfi-data (unwrap! (map-get? cdfi-institutions (get cdfi loan)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get cdfi loan)) err-unauthorized)
    (map-set business-loans loan-id
      (merge loan { approved: true })
    )
    (ok (map-set cdfi-institutions (get cdfi loan)
      (merge cdfi-data {
        total-loans: (+ (get total-loans cdfi-data) u1)
      })
    ))
  )
)

(define-public (create-housing-project (cdfi principal) (financing-amount uint) (units-count uint) (location (string-ascii 100)))
  (let
    (
      (developer tx-sender)
      (project-id (+ (var-get project-nonce) u1))
      (cdfi-data (unwrap! (map-get? cdfi-institutions cdfi) err-not-found))
    )
    (asserts! (get active cdfi-data) err-unauthorized)
    (map-set affordable-housing-projects project-id
      {
        developer: developer,
        cdfi: cdfi,
        financing-amount: financing-amount,
        units-count: units-count,
        location: location,
        approved: false,
        project-block: stacks-block-height
      }
    )
    (var-set project-nonce project-id)
    (ok project-id)
  )
)

(define-public (approve-housing-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? affordable-housing-projects project-id) err-not-found))
      (cdfi-data (unwrap! (map-get? cdfi-institutions (get cdfi project)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get cdfi project)) err-unauthorized)
    (map-set affordable-housing-projects project-id
      (merge project { approved: true })
    )
    (ok (map-set cdfi-institutions (get cdfi project)
      (merge cdfi-data {
        total-investments: (+ (get total-investments cdfi-data) u1)
      })
    ))
  )
)

(define-public (report-impact (jobs-created uint) (families-housed uint) (businesses-supported uint))
  (let
    (
      (cdfi tx-sender)
      (metric-id (+ (var-get metric-nonce) u1))
      (cdfi-data (unwrap! (map-get? cdfi-institutions cdfi) err-not-found))
    )
    (map-set impact-metrics metric-id
      {
        cdfi: cdfi,
        jobs-created: jobs-created,
        families-housed: families-housed,
        businesses-supported: businesses-supported,
        reporting-block: stacks-block-height
      }
    )
    (var-set metric-nonce metric-id)
    (ok metric-id)
  )
)

