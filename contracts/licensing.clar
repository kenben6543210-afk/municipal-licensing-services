;; Municipal Business Licensing Contract
;; Manages business permit applications, processing, and renewals

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-APPLICATION (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-NOT-FOUND (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))
(define-constant ERR-PERMIT-EXPIRED (err u105))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-application-id uint u1)

;; Application statuses
(define-constant STATUS-PENDING u0)
(define-constant STATUS-APPROVED u1)
(define-constant STATUS-REJECTED u2)
(define-constant STATUS-EXPIRED u3)

;; Data maps
(define-map applications
  { application-id: uint }
  {
    applicant: principal,
    business-name: (string-ascii 100),
    business-type: (string-ascii 50),
    status: uint,
    fee-paid: uint,
    created-at: uint,
    expires-at: (optional uint)
  }
)

(define-map permits
  { permit-id: uint }
  {
    holder: principal,
    business-name: (string-ascii 100),
    issued-at: uint,
    expires-at: uint,
    annual-fee: uint
  }
)

(define-map user-applications
  { user: principal }
  { application-ids: (list 20 uint) }
)

(define-map user-permits
  { user: principal }
  { permit-ids: (list 10 uint) }
)

;; Fee structure
(define-map license-fees
  { business-type: (string-ascii 50) }
  { application-fee: uint, annual-fee: uint }
)

;; Public functions
(define-public (submit-application (business-name (string-ascii 100)) (business-type (string-ascii 50)))
  (let
    (
      (application-id (var-get next-application-id))
      (fee-info (map-get? license-fees { business-type: business-type }))
      (required-fee (match fee-info
        some-fee (get application-fee some-fee)
        u1000000)) ;; Default fee: 1 STX
    )
    (asserts! (> (len business-name) u0) ERR-INVALID-APPLICATION)
    (asserts! (> (len business-type) u0) ERR-INVALID-APPLICATION)
    
    ;; Store application
    (map-set applications
      { application-id: application-id }
      {
        applicant: tx-sender,
        business-name: business-name,
        business-type: business-type,
        status: STATUS-PENDING,
        fee-paid: u0,
        created-at: stacks-block-height,
        expires-at: none
      }
    )
    
    ;; Update user applications
    (let
      (
        (current-apps (default-to (list) (get application-ids (map-get? user-applications { user: tx-sender }))))
        (updated-apps (unwrap! (as-max-len? (append current-apps application-id) u20) ERR-INVALID-APPLICATION))
      )
      (map-set user-applications { user: tx-sender } { application-ids: updated-apps })
    )
    
    ;; Increment application ID
    (var-set next-application-id (+ application-id u1))
    
    (ok application-id)
  )
)

(define-public (pay-application-fee (application-id uint))
  (let
    (
      (application (unwrap! (map-get? applications { application-id: application-id }) ERR-NOT-FOUND))
      (fee-info (map-get? license-fees { business-type: (get business-type application) }))
      (required-fee (match fee-info
        some-fee (get application-fee some-fee)
        u1000000))
    )
    (asserts! (is-eq (get applicant application) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status application) STATUS-PENDING) ERR-INVALID-APPLICATION)
    (asserts! (>= (stx-get-balance tx-sender) required-fee) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Transfer fee to contract owner
    (try! (stx-transfer? required-fee tx-sender (var-get contract-owner)))
    
    ;; Update application with payment
    (map-set applications
      { application-id: application-id }
      (merge application { fee-paid: required-fee })
    )
    
    (ok true)
  )
)

(define-public (process-application (application-id uint) (approve bool))
  (let
    (
      (application (unwrap! (map-get? applications { application-id: application-id }) ERR-NOT-FOUND))
      (new-status (if approve STATUS-APPROVED STATUS-REJECTED))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status application) STATUS-PENDING) ERR-INVALID-APPLICATION)
    (asserts! (> (get fee-paid application) u0) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Update application status
    (map-set applications
      { application-id: application-id }
      (merge application {
        status: new-status,
        expires-at: (if approve (some (+ stacks-block-height u52560)) none) ;; ~1 year
      })
    )
    
    (ok new-status)
  )
)

(define-public (issue-permit (application-id uint))
  (let
    (
      (application (unwrap! (map-get? applications { application-id: application-id }) ERR-NOT-FOUND))
      (permit-id application-id) ;; Use same ID for simplicity
      (fee-info (map-get? license-fees { business-type: (get business-type application) }))
      (annual-fee (match fee-info
        some-fee (get annual-fee some-fee)
        u5000000)) ;; Default annual fee: 5 STX
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status application) STATUS-APPROVED) ERR-INVALID-APPLICATION)
    
    ;; Create permit
    (map-set permits
      { permit-id: permit-id }
      {
        holder: (get applicant application),
        business-name: (get business-name application),
        issued-at: stacks-block-height,
        expires-at: (+ stacks-block-height u52560), ;; 1 year
        annual-fee: annual-fee
      }
    )
    
    ;; Update user permits
    (let
      (
        (holder (get applicant application))
        (current-permits (default-to (list) (get permit-ids (map-get? user-permits { user: holder }))))
        (updated-permits (unwrap! (as-max-len? (append current-permits permit-id) u10) ERR-INVALID-APPLICATION))
      )
      (map-set user-permits { user: holder } { permit-ids: updated-permits })
    )
    
    (ok permit-id)
  )
)

(define-public (set-license-fees (business-type (string-ascii 50)) (application-fee uint) (annual-fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set license-fees
      { business-type: business-type }
      { application-fee: application-fee, annual-fee: annual-fee }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-application (application-id uint))
  (map-get? applications { application-id: application-id })
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-user-applications (user principal))
  (map-get? user-applications { user: user })
)

(define-read-only (get-user-permits (user principal))
  (map-get? user-permits { user: user })
)

(define-read-only (get-license-fee (business-type (string-ascii 50)))
  (map-get? license-fees { business-type: business-type })
)

(define-read-only (is-permit-valid (permit-id uint))
  (match (map-get? permits { permit-id: permit-id })
    some-permit (< stacks-block-height (get expires-at some-permit))
    false
  )
)
