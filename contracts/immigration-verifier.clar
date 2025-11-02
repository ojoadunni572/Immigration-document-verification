;; Immigration Document Verification System
;; Secure platform for verifying work permits, visas, and citizenship documents

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-expired (err u102))
(define-constant err-invalid (err u103))
(define-constant err-already-exists (err u104))

(define-data-var document-counter uint u0)
(define-data-var verification-counter uint u0)

(define-map immigration-documents
  { document-id: uint }
  {
    holder: principal,
    document-type: (string-ascii 50),
    document-hash: (buff 32),
    issue-date: uint,
    expiry-date: uint,
    issuing-authority: principal,
    status: (string-ascii 20),
    country-code: (string-ascii 3),
    verified: bool
  }
)

(define-map document-holders
  { holder: principal }
  {
    total-documents: uint,
    active-documents: uint,
    registered-at: uint
  }
)

(define-map verification-requests
  { verification-id: uint }
  {
    document-id: uint,
    requester: principal,
    request-type: (string-ascii 50),
    requested-at: uint,
    verified: bool,
    verified-by: (optional principal)
  }
)

(define-map authorized-verifiers
  { verifier: principal }
  {
    authorized: bool,
    organization: (string-ascii 100),
    verification-count: uint,
    authorized-at: uint
  }
)

(define-map employer-verifications
  { employer: principal, document-id: uint }
  {
    verified: bool,
    verified-at: uint,
    employment-start: uint,
    employment-end: uint
  }
)

(define-map document-status-history
  { document-id: uint, status-change: uint }
  {
    previous-status: (string-ascii 20),
    new-status: (string-ascii 20),
    changed-by: principal,
    changed-at: uint,
    reason: (string-utf8 256)
  }
)

;; Read-only functions
(define-read-only (get-document (document-id uint))
  (ok (map-get? immigration-documents { document-id: document-id }))
)

(define-read-only (get-holder-info (holder principal))
  (ok (map-get? document-holders { holder: holder }))
)

(define-read-only (is-document-valid (document-id uint))
  (match (map-get? immigration-documents { document-id: document-id })
    doc (ok (and 
      (is-eq (get status doc) "active")
      (> (get expiry-date doc) block-height)
      (get verified doc)
    ))
    (ok false)
  )
)

(define-read-only (is-authorized-verifier (verifier principal))
  (match (map-get? authorized-verifiers { verifier: verifier })
    entry (ok (get authorized entry))
    (ok false)
  )
)

(define-read-only (get-verification-request (verification-id uint))
  (ok (map-get? verification-requests { verification-id: verification-id }))
)

;; Register document holder
(define-public (register-holder)
  (begin
    (asserts! (is-none (map-get? document-holders { holder: tx-sender })) err-already-exists)
    (map-set document-holders
      { holder: tx-sender }
      {
        total-documents: u0,
        active-documents: u0,
        registered-at: block-height
      }
    )
    (ok true)
  )
)

;; Submit immigration document
(define-public (submit-document
  (document-type (string-ascii 50))
  (document-hash (buff 32))
  (expiry-date uint)
  (country-code (string-ascii 3))
)
  (let
    (
      (document-id (+ (var-get document-counter) u1))
      (holder-info (unwrap! (map-get? document-holders { holder: tx-sender }) err-unauthorized))
    )
    (asserts! (> expiry-date block-height) err-invalid)
    
    (map-set immigration-documents
      { document-id: document-id }
      {
        holder: tx-sender,
        document-type: document-type,
        document-hash: document-hash,
        issue-date: block-height,
        expiry-date: expiry-date,
        issuing-authority: contract-owner,
        status: "pending",
        country-code: country-code,
        verified: false
      }
    )
    
    (map-set document-holders
      { holder: tx-sender }
      (merge holder-info { total-documents: (+ (get total-documents holder-info) u1) })
    )
    
    (var-set document-counter document-id)
    (ok document-id)
  )
)

;; Authorize verifier
(define-public (authorize-verifier
  (verifier principal)
  (organization (string-ascii 100))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (map-set authorized-verifiers
      { verifier: verifier }
      {
        authorized: true,
        organization: organization,
        verification-count: u0,
        authorized-at: block-height
      }
    )
    (ok true)
  )
)

;; Verify document
(define-public (verify-document (document-id uint))
  (let
    (
      (document (unwrap! (map-get? immigration-documents { document-id: document-id }) err-not-found))
      (verifier-info (unwrap! (map-get? authorized-verifiers { verifier: tx-sender }) err-unauthorized))
      (holder-info (unwrap! (map-get? document-holders { holder: (get holder document) }) err-not-found))
    )
    (asserts! (get authorized verifier-info) err-unauthorized)
    (asserts! (is-eq (get status document) "pending") err-invalid)
    
    (map-set immigration-documents
      { document-id: document-id }
      (merge document { 
        status: "active",
        verified: true,
        issuing-authority: tx-sender
      })
    )
    
    (map-set authorized-verifiers
      { verifier: tx-sender }
      (merge verifier-info { verification-count: (+ (get verification-count verifier-info) u1) })
    )
    
    (map-set document-holders
      { holder: (get holder document) }
      (merge holder-info { active-documents: (+ (get active-documents holder-info) u1) })
    )
    
    (ok true)
  )
)

;; Request verification
(define-public (request-verification
  (document-id uint)
  (request-type (string-ascii 50))
)
  (let
    (
      (verification-id (+ (var-get verification-counter) u1))
      (document (unwrap! (map-get? immigration-documents { document-id: document-id }) err-not-found))
    )
    (asserts! (get verified document) err-invalid)
    
    (map-set verification-requests
      { verification-id: verification-id }
      {
        document-id: document-id,
        requester: tx-sender,
        request-type: request-type,
        requested-at: block-height,
        verified: false,
        verified-by: none
      }
    )
    
    (var-set verification-counter verification-id)
    (ok verification-id)
  )
)

;; Employer verification
(define-public (employer-verify
  (document-id uint)
  (employment-end uint)
)
  (let
    (
      (document (unwrap! (map-get? immigration-documents { document-id: document-id }) err-not-found))
    )
    (asserts! (unwrap! (is-document-valid document-id) err-invalid) err-expired)
    
    (map-set employer-verifications
      { employer: tx-sender, document-id: document-id }
      {
        verified: true,
        verified-at: block-height,
        employment-start: block-height,
        employment-end: employment-end
      }
    )
    (ok true)
  )
)

;; Update document status
(define-public (update-document-status
  (document-id uint)
  (new-status (string-ascii 20))
  (reason (string-utf8 256))
)
  (let
    (
      (document (unwrap! (map-get? immigration-documents { document-id: document-id }) err-not-found))
      (verifier-info (unwrap! (map-get? authorized-verifiers { verifier: tx-sender }) err-unauthorized))
    )
    (asserts! (get authorized verifier-info) err-unauthorized)
    
    (map-set document-status-history
      { document-id: document-id, status-change: block-height }
      {
        previous-status: (get status document),
        new-status: new-status,
        changed-by: tx-sender,
        changed-at: block-height,
        reason: reason
      }
    )
    
    (map-set immigration-documents
      { document-id: document-id }
      (merge document { status: new-status })
    )
    (ok true)
  )
)

;; Revoke document
(define-public (revoke-document
  (document-id uint)
  (reason (string-utf8 256))
)
  (let
    (
      (document (unwrap! (map-get? immigration-documents { document-id: document-id }) err-not-found))
    )
    (asserts! (or 
      (is-eq tx-sender contract-owner)
      (is-eq tx-sender (get issuing-authority document))
    ) err-unauthorized)
    
    (try! (update-document-status document-id "revoked" reason))
    (ok true)
  )
)

;; Initialize
(begin
  (var-set document-counter u0)
  (var-set verification-counter u0)
)
