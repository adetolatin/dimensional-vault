;; dimensional-trophy-core

;; Primary system administrator designation
(define-constant VAULT-MASTER tx-sender)

;; Comprehensive error code definitions for system operations
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ENTRY (err u302)) 
(define-constant ERR-INVALID-LABEL (err u303))
(define-constant ERR-DIMENSION-OUT-OF-RANGE (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-INVALID-TARGET (err u306))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u308))

;; Global asset tracking counter for unique identification generation
(define-data-var total-asset-registry uint u0)

;; Core asset registry mapping structure for comprehensive data storage
(define-map vault-entries
  { asset-id: uint }
  {
    title-designation: (string-ascii 64),
    current-holder: principal,
    size-specification: uint,
    creation-timestamp: uint,
    descriptive-content: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access authorization mapping for granular permission control
(define-map authorization-matrix
  { asset-id: uint, participant: principal }
  { permission-active: bool }
)

;; Utility function for asset existence verification in registry
(define-private (check-asset-presence (target-id uint))
  (is-some (map-get? vault-entries { asset-id: target-id }))
)

;; Owner validation utility for security verification processes
(define-private (confirm-ownership-status (target-id uint) (candidate-owner principal))
  (match (map-get? vault-entries { asset-id: target-id })
    existing-record (is-eq (get current-holder existing-record) candidate-owner)
    false
  )
)

;; Tag classification validation processor for metadata integrity
(define-private (verify-tag-array-validity (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-individual-tag tag-collection)) (len tag-collection))
  )
)

;; Individual tag format validation helper function
(define-private (validate-individual-tag (single-tag (string-ascii 32)))
  (and 
    (> (len single-tag) u0)
    (< (len single-tag) u33)
  )
)

;; String length boundary verification utility
(define-private (check-string-constraints (input-text (string-ascii 64)) (min-size uint) (max-size uint))
  (and 
    (>= (len input-text) min-size)
    (<= (len input-text) max-size)
  )
)

;; Asset counter increment management for unique ID assignment
(define-private (increment-asset-counter)
  (let ((current-value (var-get total-asset-registry)))
    (var-set total-asset-registry (+ current-value u1))
    (ok current-value)
  )
)

;; Dimension extraction utility for asset specifications retrieval
(define-private (get-asset-size-data (target-id uint))
  (default-to u0 
    (get size-specification 
      (map-get? vault-entries { asset-id: target-id })
    )
  )
)

;; Title format validation processor for nomenclature standards
(define-public (check-title-format-compliance (input-title (string-ascii 64)))
  (ok (and (> (len input-title) u0) (<= (len input-title) u64)))
)

;; Asset registration function for new collectible item creation
(define-public (create-vault-entry (asset-title (string-ascii 64)) (asset-dimensions uint) (asset-description (string-ascii 128)) (asset-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-asset-registry) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-INVALID-LABEL)
    (asserts! (and (> asset-dimensions u0) (< asset-dimensions u1000000000)) ERR-DIMENSION-OUT-OF-RANGE)
    (asserts! (and (> (len asset-description) u0) (< (len asset-description) u129)) ERR-INVALID-LABEL)
    (asserts! (verify-tag-array-validity asset-tags) ERR-INVALID-LABEL)

    ;; Asset record initialization in vault registry
    (map-insert vault-entries
      { asset-id: next-asset-id }
      {
        title-designation: asset-title,
        current-holder: tx-sender,
        size-specification: asset-dimensions,
        creation-timestamp: block-height,
        descriptive-content: asset-description,
        classification-tags: asset-tags
      }
    )

    ;; Creator permission establishment
    (map-insert authorization-matrix
      { asset-id: next-asset-id, participant: tx-sender }
      { permission-active: true }
    )

    ;; Registry counter update
    (var-set total-asset-registry next-asset-id)
    (ok next-asset-id)
  )
)

;; Description content retrieval function for asset information access
(define-public (fetch-asset-description (target-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? vault-entries { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get descriptive-content asset-data))
  )
)

;; Classification tag counting utility for metadata analysis
(define-public (calculate-tag-quantity (target-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? vault-entries { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags asset-data)))
  )
)

;; Ownership transfer protocol for asset proprietorship changes
(define-public (execute-ownership-transfer (target-id uint) (destination-holder principal))
  (let
    (
      (current-record (unwrap! (map-get? vault-entries { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (check-asset-presence target-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-holder current-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Ownership record modification
    (map-set vault-entries
      { asset-id: target-id }
      (merge current-record { current-holder: destination-holder })
    )
    (ok true)
  )
)

;; Asset modification protocol for comprehensive data updates
(define-public (modify-vault-specifications (target-id uint) (updated-title (string-ascii 64)) (updated-dimensions uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? vault-entries { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Security and validation checkpoint sequence
    (asserts! (check-asset-presence target-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-holder existing-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-LABEL)
    (asserts! (and (> updated-dimensions u0) (< updated-dimensions u1000000000)) ERR-DIMENSION-OUT-OF-RANGE)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-INVALID-LABEL)
    (asserts! (verify-tag-array-validity updated-tags) ERR-INVALID-LABEL)

    ;; Complete record update execution
    (map-set vault-entries
      { asset-id: target-id }
      (merge existing-record { 
        title-designation: updated-title, 
        size-specification: updated-dimensions, 
        descriptive-content: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Asset removal protocol for permanent vault deregistration
(define-public (purge-vault-entry (target-id uint))
  (let
    (
      (existing-record (unwrap! (map-get? vault-entries { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (check-asset-presence target-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-holder existing-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Permanent record elimination from vault registry
    (map-delete vault-entries { asset-id: target-id })
    (ok true)
  )
)

