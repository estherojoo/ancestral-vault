;; Ancestral Legacy Protection Framework
;;
;; A comprehensive digital solution for preserving and validating family heirlooms, treasured possessions, and ancestral artifacts through blockchain technology.
;; This framework provides secure authentication, transfer, and verification services
;; for items of significant personal or cultural value.

;; =========================================================
;; Section 1: Data Storage Architecture
;; =========================================================

;; Heirloom record ledger
(define-map heirloom-catalogue
  { item-id: uint }
  {
    item-label: (string-ascii 64),
    custodian: principal,
    item-metrics: uint,
    registration-timestamp: uint,
    item-description: (string-ascii 128),
    item-classifications: (list 10 (string-ascii 32))
  }
)

;; Authentication expert registry
(define-map accredited-appraisers
  { expert-id: principal }
  { certification-active: bool }
)

;; Heirloom authenticity certificates
(define-map authentication-certificates
  { item-id: uint }
  {
    certification-valid: bool,
    certified-by: principal,
    certification-timestamp: uint,
    expert-observations: (string-ascii 256)
  }
)

;; Heirloom viewing permissions
(define-map viewing-permissions
  { item-id: uint, viewer: principal }
  { permission-granted: bool }
)

;; =========================================================
;; Section 2: System Response Codes
;; =========================================================

(define-constant error-unauthorized-access (err u300))
(define-constant error-item-not-found (err u301))
(define-constant error-duplicate-item (err u302))
(define-constant error-invalid-item-label (err u303))
(define-constant error-invalid-metrics (err u304))
(define-constant error-access-denied (err u305))
(define-constant error-prohibited-action (err u306))
(define-constant error-private-item (err u307))
(define-constant error-invalid-classification (err u308))


;; =========================================================
;; Section 3: Core Administrative Structures
;; =========================================================

;; Vault overseer - automatically assigns contract deployer as administrator
(define-constant vault-custodian tx-sender)

;; Total heirloom count tracker
(define-data-var heirloom-counter uint u0)

;; =========================================================
;; Section 4: Utility Functions
;; =========================================================

;; Retrieve heirloom dimensions
(define-private (get-item-dimensions (item-id uint))
  (default-to u0
    (get item-metrics
      (map-get? heirloom-catalogue { item-id: item-id })
    )
  )
)

;; Evaluate classification validity
(define-private (validate-classification (classification (string-ascii 32)))
  (and
    (> (len classification) u0)
    (< (len classification) u33)
  )
)

;; Verify all classifications meet requirements
(define-private (validate-classification-list (classifications (list 10 (string-ascii 32))))
  (and
    (> (len classifications) u0)
    (<= (len classifications) u10)
    (is-eq (len (filter validate-classification classifications)) (len classifications))
  )
)

;; Confirm heirloom exists in catalogue
(define-private (is-item-registered (item-id uint))
  (is-some (map-get? heirloom-catalogue { item-id: item-id }))
)

;; Verify custodian status
(define-private (is-item-custodian (item-id uint) (user principal))
  (match (map-get? heirloom-catalogue { item-id: item-id })
    record-data (is-eq (get custodian record-data) user)
    false
  )
)

;; =========================================================
;; Section 5: Core Operational Functions
;; =========================================================

;; Document a new family heirloom
(define-public (catalogue-heirloom 
                (label (string-ascii 64)) 
                (metrics uint) 
                (description (string-ascii 128)) 
                (classifications (list 10 (string-ascii 32))))
  (let
    (
      (new-item-id (+ (var-get heirloom-counter) u1))
    )
    ;; Input validation
    (asserts! (> (len label) u0) error-invalid-item-label)
    (asserts! (< (len label) u65) error-invalid-item-label)
    (asserts! (> metrics u0) error-invalid-metrics)
    (asserts! (< metrics u1000000000) error-invalid-metrics)
    (asserts! (> (len description) u0) error-invalid-item-label)
    (asserts! (< (len description) u129) error-invalid-item-label)
    (asserts! (validate-classification-list classifications) error-invalid-classification)

    ;; Create new heirloom record
    (map-insert heirloom-catalogue
      { item-id: new-item-id }
      {
        item-label: label,
        custodian: tx-sender,
        item-metrics: metrics,
        registration-timestamp: block-height,
        item-description: description,
        item-classifications: classifications
      }
    )

    ;; Grant access to custodian
    (map-insert viewing-permissions
      { item-id: new-item-id, viewer: tx-sender }
      { permission-granted: true }
    )

    ;; Update heirloom counter
    (var-set heirloom-counter new-item-id)

    ;; Return identifier
    (ok new-item-id)
  )
)

;; Transfer heirloom to new custodian
(define-public (transfer-heirloom-custody (item-id uint) (new-custodian principal))
  (let
    (
      (item-record (unwrap! (map-get? heirloom-catalogue { item-id: item-id }) error-item-not-found))
    )
    ;; Validation
    (asserts! (is-item-registered item-id) error-item-not-found)
    (asserts! (is-eq (get custodian item-record) tx-sender) error-prohibited-action)

    ;; Update custodian information
    (map-set heirloom-catalogue
      { item-id: item-id }
      (merge item-record { custodian: new-custodian })
    )

    (ok true)
  )
)

;; Update heirloom record information
(define-public (update-heirloom-record 
                (item-id uint) 
                (new-label (string-ascii 64)) 
                (new-metrics uint) 
                (new-description (string-ascii 128)) 
                (new-classifications (list 10 (string-ascii 32))))
  (let
    (
      (item-record (unwrap! (map-get? heirloom-catalogue { item-id: item-id }) error-item-not-found))
    )
    ;; Validation checks
    (asserts! (is-item-registered item-id) error-item-not-found)
    (asserts! (is-eq (get custodian item-record) tx-sender) error-prohibited-action)

    ;; Input validation
    (asserts! (> (len new-label) u0) error-invalid-item-label)
    (asserts! (< (len new-label) u65) error-invalid-item-label)
    (asserts! (> new-metrics u0) error-invalid-metrics)
    (asserts! (< new-metrics u1000000000) error-invalid-metrics)
    (asserts! (> (len new-description) u0) error-invalid-item-label)
    (asserts! (< (len new-description) u129) error-invalid-item-label)
    (asserts! (validate-classification-list new-classifications) error-invalid-classification)

    ;; Apply record updates
    (map-set heirloom-catalogue
      { item-id: item-id }
      (merge item-record { 
        item-label: new-label, 
        item-metrics: new-metrics, 
        item-description: new-description, 
        item-classifications: new-classifications 
      })
    )

    (ok true)
  )
)

;; Remove heirloom from catalogue
(define-public (withdraw-heirloom (item-id uint))
  (let
    (
      (item-record (unwrap! (map-get? heirloom-catalogue { item-id: item-id }) error-item-not-found))
    )
    ;; Verification
    (asserts! (is-item-registered item-id) error-item-not-found)
    (asserts! (is-eq (get custodian item-record) tx-sender) error-prohibited-action)

    ;; Delete record
    (map-delete heirloom-catalogue { item-id: item-id })

    (ok true)
  )
)

;; =========================================================
;; Section 6: Access Management System
;; =========================================================

;; Revoke viewing access
(define-public (revoke-viewing-access (item-id uint) (viewer principal))
  (let
    (
      (item-record (unwrap! (map-get? heirloom-catalogue { item-id: item-id }) error-item-not-found))
    )
    ;; Validation
    (asserts! (is-item-registered item-id) error-item-not-found)
    (asserts! (is-eq (get custodian item-record) tx-sender) error-prohibited-action)
    (asserts! (not (is-eq viewer tx-sender)) error-invalid-item-label) ;; Custodian can't revoke own access

    ;; Remove permission
    (map-delete viewing-permissions { item-id: item-id, viewer: viewer })

    (ok true)
  )
)

;; Request heirloom information
(define-public (view-heirloom-record (item-id uint))
  (let
    (
      (item-record (unwrap! (map-get? heirloom-catalogue { item-id: item-id }) error-item-not-found))
      (access-record (map-get? viewing-permissions { item-id: item-id, viewer: tx-sender }))
    )
    ;; Verify record exists
    (asserts! (is-item-registered item-id) error-item-not-found)

    ;; Verify access permission
    (asserts! (or 
                (is-eq (get custodian item-record) tx-sender)
                (is-some access-record)
                (and (is-some access-record) (get permission-granted (unwrap! access-record error-private-item)))
              ) 
              error-private-item)

    ;; Return record data
    (ok item-record)
  )
)

;; =========================================================
;; Section 7: Authentication Framework
;; =========================================================

;; Authenticate heirloom validity
(define-public (authenticate-heirloom (item-id uint) (appraiser-notes (string-ascii 256)))
  (let
    (
      (item-record (unwrap! (map-get? heirloom-catalogue { item-id: item-id }) error-item-not-found))
      (appraiser-credentials (unwrap! (map-get? accredited-appraisers { expert-id: tx-sender }) error-prohibited-action))
    )
    ;; Verify record exists
    (asserts! (is-item-registered item-id) error-item-not-found)

    ;; Verify appraiser credentials
    (asserts! (get certification-active appraiser-credentials) error-prohibited-action)

    (ok true)
  )
)

