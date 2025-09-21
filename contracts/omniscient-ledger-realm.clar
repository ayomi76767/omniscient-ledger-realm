;; omniscient-ledger-realm - Data Repository Management System

;; System Error Response Codes
(define-constant ERR_UNAUTHORIZED_ACCESS (err u101))
(define-constant ERR_ENTRY_NOT_FOUND (err u102))
(define-constant ERR_DUPLICATE_ENTRY (err u103))
(define-constant ERR_INVALID_FORMAT (err u104))
(define-constant ERR_PARAMETER_VIOLATION (err u105))
(define-constant ERR_ACCESS_DENIED (err u106))
(define-constant ERR_INVALID_METRICS (err u107))
(define-constant ERR_OWNERSHIP_MISMATCH (err u108))
(define-constant ERR_ADMIN_REQUIRED (err u109))

;; Protocol Administrator Identity
(define-constant protocol-administrator tx-sender)

;; Global Entry Sequence Tracker
(define-data-var entry-sequence-tracker uint u0)

;; Data Entry Storage Structure
(define-map quantum-data-vault
  { entry-id: uint }
  {
    title-identifier: (string-ascii 64),
    creator-address: principal,
    data-size-metric: uint,
    creation-timestamp: uint,
    description-text: (string-ascii 128),
    category-labels: (list 10 (string-ascii 32))
  }
)

;; Access Permission Management Structure
(define-map permission-registry
  { entry-id: uint, viewer-address: principal }
  { has-read-access: bool }
)

;; Internal Validation Functions

;; Check if data entry exists in vault
(define-private (entry-exists-in-vault (entry-id uint))
  (is-some (map-get? quantum-data-vault { entry-id: entry-id }))
)

;; Validate creator ownership of entry
(define-private (validate-creator-ownership (entry-id uint) (claimed-creator principal))
  (match (map-get? quantum-data-vault { entry-id: entry-id })
    entry-info (is-eq (get creator-address entry-info) claimed-creator)
    false
  )
)

;; Extract data size from entry
(define-private (get-entry-data-size (entry-id uint))
  (default-to u0
    (get data-size-metric
      (map-get? quantum-data-vault { entry-id: entry-id })
    )
  )
)

;; Validate individual category label format
(define-private (validate-single-label (label-item (string-ascii 32)))
  (and 
    (> (len label-item) u0)
    (< (len label-item) u33)
  )
)

;; Validate complete category label collection
(define-private (validate-label-collection (label-list (list 10 (string-ascii 32))))
  (and
    (> (len label-list) u0)
    (<= (len label-list) u10)
    (is-eq (len (filter validate-single-label label-list)) (len label-list))
  )
)

;; Public Interface Functions

;; Create new data entry in quantum vault
(define-public (create-quantum-entry 
  (title-identifier (string-ascii 64))
  (data-size-metric uint)
  (description-text (string-ascii 128))
  (category-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (new-entry-id (+ (var-get entry-sequence-tracker) u1))
    )
    ;; Input validation checks
    (asserts! (> (len title-identifier) u0) ERR_PARAMETER_VIOLATION)
    (asserts! (< (len title-identifier) u65) ERR_PARAMETER_VIOLATION)
    (asserts! (> data-size-metric u0) ERR_INVALID_METRICS)
    (asserts! (< data-size-metric u1000000000) ERR_INVALID_METRICS)
    (asserts! (> (len description-text) u0) ERR_PARAMETER_VIOLATION)
    (asserts! (< (len description-text) u129) ERR_PARAMETER_VIOLATION)
    (asserts! (validate-label-collection category-labels) ERR_INVALID_FORMAT)

    ;; Store entry data in quantum vault
    (map-insert quantum-data-vault
      { entry-id: new-entry-id }
      {
        title-identifier: title-identifier,
        creator-address: tx-sender,
        data-size-metric: data-size-metric,
        creation-timestamp: block-height,
        description-text: description-text,
        category-labels: category-labels
      }
    )

    ;; Grant initial access to creator
    (map-insert permission-registry
      { entry-id: new-entry-id, viewer-address: tx-sender }
      { has-read-access: true }
    )

    ;; Update global sequence counter
    (var-set entry-sequence-tracker new-entry-id)
    (ok new-entry-id)
  )
)

;; Modify existing entry parameters
(define-public (modify-entry-parameters 
  (entry-id uint)
  (new-title-identifier (string-ascii 64))
  (new-data-size-metric uint)
  (new-description-text (string-ascii 128))
  (new-category-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (current-entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Security and validation checks
    (asserts! (entry-exists-in-vault entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get creator-address current-entry-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (> (len new-title-identifier) u0) ERR_PARAMETER_VIOLATION)
    (asserts! (< (len new-title-identifier) u65) ERR_PARAMETER_VIOLATION)
    (asserts! (> new-data-size-metric u0) ERR_INVALID_METRICS)
    (asserts! (< new-data-size-metric u1000000000) ERR_INVALID_METRICS)
    (asserts! (> (len new-description-text) u0) ERR_PARAMETER_VIOLATION)
    (asserts! (< (len new-description-text) u129) ERR_PARAMETER_VIOLATION)
    (asserts! (validate-label-collection new-category-labels) ERR_INVALID_FORMAT)

    ;; Apply parameter updates
    (map-set quantum-data-vault
      { entry-id: entry-id }
      (merge current-entry-data { 
        title-identifier: new-title-identifier, 
        data-size-metric: new-data-size-metric, 
        description-text: new-description-text, 
        category-labels: new-category-labels 
      })
    )
    (ok true)
  )
)

;; Transfer entry ownership to new address
(define-public (transfer-entry-ownership (entry-id uint) (new-owner-address principal))
  (let
    (
      (current-entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Ownership verification
    (asserts! (entry-exists-in-vault entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get creator-address current-entry-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    ;; Execute ownership transfer
    (map-set quantum-data-vault
      { entry-id: entry-id }
      (merge current-entry-data { creator-address: new-owner-address })
    )
    (ok true)
  )
)

;; Grant read access to specific viewer
(define-public (authorize-viewer-access (entry-id uint) (viewer-address principal))
  (let
    (
      (current-entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Authorization checks
    (asserts! (entry-exists-in-vault entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get creator-address current-entry-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (ok true)
  )
)

;; Revoke read access from specific viewer
(define-public (revoke-viewer-access (entry-id uint) (target-viewer principal))
  (let
    (
      (current-entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Authorization and safety checks
    (asserts! (entry-exists-in-vault entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get creator-address current-entry-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (not (is-eq target-viewer (get creator-address current-entry-data))) ERR_ACCESS_DENIED)

    ;; Update permission registry
    (map-set permission-registry
      { entry-id: entry-id, viewer-address: target-viewer }
      { has-read-access: false }
    )
    (ok true)
  )
)

;; Data Retrieval Functions

;; Retrieve entry category labels
(define-public (fetch-entry-categories (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get category-labels entry-data))
  )
)

;; Retrieve entry creator address
(define-public (fetch-entry-creator (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get creator-address entry-data))
  )
)

;; Retrieve entry creation timestamp
(define-public (fetch-creation-timestamp (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get creation-timestamp entry-data))
  )
)

;; Retrieve entry data size metric
(define-public (fetch-data-size-metric (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get data-size-metric entry-data))
  )
)

;; Retrieve entry description text
(define-public (fetch-description-content (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-data-vault { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get description-text entry-data))
  )
)

;; System Statistics Functions

;; Get total number of entries created
(define-public (get-total-entry-count)
  (ok (var-get entry-sequence-tracker))
)

;; Access Control Verification

;; Verify viewer access permissions
(define-public (verify-viewer-permissions (entry-id uint) (viewer-address principal))
  (let
    (
      (permission-data (unwrap! (map-get? permission-registry { entry-id: entry-id, viewer-address: viewer-address }) ERR_ACCESS_DENIED))
    )
    (ok (get has-read-access permission-data))
  )
)

