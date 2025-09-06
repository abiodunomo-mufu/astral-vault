;; Astral Token Repository - Cosmic-themed asset management system

;; -----------------------------
;; System Configuration
;; -----------------------------

;; Primary system operator designation
(define-constant VAULT-OPERATOR tx-sender)

;; Response code definitions for error handling
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ASSET-ID (err u302))  
(define-constant ERR-TITLE-VALIDATION-FAILED (err u303))
(define-constant ERR-SIZE-PARAMETERS-INVALID (err u304))
(define-constant ERR-AUTHORIZATION-DENIED (err u305))
(define-constant ERR-INVALID-DESTINATION (err u306))
(define-constant ERR-OPERATOR-ACCESS-ONLY (err u307))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u308))

;; -----------------------------
;; State Management Variables
;; -----------------------------

;; Global asset counter for unique identification
(define-data-var total-vault-assets uint u0)

;; -----------------------------
;; Core Data Mapping Structures  
;; -----------------------------

;; Primary asset registry with comprehensive metadata
(define-map vault-asset-registry
  { asset-id: uint }
  {
    title: (string-ascii 64),
    curator: principal,
    size-metric: uint,
    creation-height: uint,
    description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for fine-grained permissions
(define-map curator-access-matrix
  { asset-id: uint, curator-principal: principal }
  { has-access: bool }
)

;; -----------------------------
;; Internal Validation Functions
;; -----------------------------

;; Asset existence verification in vault registry
(define-private (asset-registered-in-vault? (asset-id uint))
  (is-some (map-get? vault-asset-registry { asset-id: asset-id }))
)

;; Ownership authentication mechanism
(define-private (confirm-asset-ownership? (asset-id uint) (claiming-curator principal))
  (match (map-get? vault-asset-registry { asset-id: asset-id })
    vault-record (is-eq (get curator vault-record) claiming-curator)
    false
  )
)

;; Classification tag format compliance check
(define-private (validate-tag-specification? (tag-entry (string-ascii 32)))
  (and 
    (> (len tag-entry) u0)
    (< (len tag-entry) u33)
  )
)

;; Tag collection integrity validation
(define-private (verify-tag-collection? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-tag-specification? tag-collection)) (len tag-collection))
  )
)

;; String content boundary verification utility
(define-private (check-content-bounds (text-content (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len text-content) min-chars)
    (<= (len text-content) max-chars)
  )
)

;; Asset counter increment operation
(define-private (increment-asset-counter)
  (let ((current-count (var-get total-vault-assets)))
    (var-set total-vault-assets (+ current-count u1))
    (ok current-count)
  )
)

;; Size metric extraction from registry
(define-private (get-asset-size-metric (asset-id uint))
  (default-to u0 
    (get size-metric 
      (map-get? vault-asset-registry { asset-id: asset-id })
    )
  )
)

;; -----------------------------
;; Asset Registration Functions
;; -----------------------------

;; Create new digital asset entry in vault
(define-public (create-vault-asset (title (string-ascii 64)) (size-metric uint) (description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-vault-assets) u1))
    )
    ;; Parameter validation sequence
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-TITLE-VALIDATION-FAILED)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-SIZE-PARAMETERS-INVALID)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-TITLE-VALIDATION-FAILED)
    (asserts! (verify-tag-collection? classification-tags) ERR-TITLE-VALIDATION-FAILED)

    ;; Asset registry insertion
    (map-insert vault-asset-registry
      { asset-id: next-asset-id }
      {
        title: title,
        curator: tx-sender,
        size-metric: size-metric,
        creation-height: block-height,
        description: description,
        classification-tags: classification-tags
      }
    )

    ;; Curator access privileges initialization
    (map-insert curator-access-matrix
      { asset-id: next-asset-id, curator-principal: tx-sender }
      { has-access: true }
    )

    ;; Counter update and return new identifier
    (var-set total-vault-assets next-asset-id)
    (ok next-asset-id)
  )
)

;; -----------------------------
;; Asset Information Retrieval Functions
;; -----------------------------

;; Extract asset description from vault records
(define-public (get-asset-description (asset-id uint))
  (let
    (
      (vault-record (unwrap! (map-get? vault-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description vault-record))
  )
)

;; Verify curator access permissions for asset
(define-public (check-curator-permissions (asset-id uint) (curator-principal principal))
  (let
    (
      (access-record (map-get? curator-access-matrix { asset-id: asset-id, curator-principal: curator-principal }))
    )
    (ok (is-some access-record))
  )
)

;; Calculate total classification tags for asset
(define-public (compute-tag-count (asset-id uint))
  (let
    (
      (vault-record (unwrap! (map-get? vault-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags vault-record)))
  )
)

;; Title format validation service
(define-public (verify-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; -----------------------------
;; Asset Management Operations
;; -----------------------------

;; Execute asset ownership transfer protocol
(define-public (execute-ownership-transfer (asset-id uint) (destination-curator principal))
  (let
    (
      (vault-record (unwrap! (map-get? vault-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered-in-vault? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get curator vault-record) tx-sender) ERR-AUTHORIZATION-DENIED)

    ;; Registry update with new curator assignment
    (map-set vault-asset-registry
      { asset-id: asset-id }
      (merge vault-record { curator: destination-curator })
    )
    (ok true)
  )
)

;; Comprehensive asset metadata modification
(define-public (modify-asset-metadata (asset-id uint) (updated-title (string-ascii 64)) (updated-size-metric uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-record (unwrap! (map-get? vault-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (asset-registered-in-vault? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get curator vault-record) tx-sender) ERR-AUTHORIZATION-DENIED)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-TITLE-VALIDATION-FAILED)
    (asserts! (and (> updated-size-metric u0) (< updated-size-metric u1000000000)) ERR-SIZE-PARAMETERS-INVALID)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-TITLE-VALIDATION-FAILED)
    (asserts! (verify-tag-collection? updated-tags) ERR-TITLE-VALIDATION-FAILED)

    ;; Registry update with revised metadata
    (map-set vault-asset-registry
      { asset-id: asset-id }
      (merge vault-record { 
        title: updated-title, 
        size-metric: updated-size-metric, 
        description: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Permanent asset removal from vault
(define-public (remove-vault-asset (asset-id uint))
  (let
    (
      (vault-record (unwrap! (map-get? vault-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered-in-vault? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get curator vault-record) tx-sender) ERR-AUTHORIZATION-DENIED)

    ;; Registry deletion operation
    (map-delete vault-asset-registry { asset-id: asset-id })
    (ok true)
  )
)

