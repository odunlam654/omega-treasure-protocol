;; omega-treasure-protocol - digital asset management system for secure handling of unique quantum collectibles

;; -----------------------------
;; System Configuration Constants
;; -----------------------------
(define-constant PROTOCOL-OWNER tx-sender)

;; Error handling constants for system operations
(define-constant ERR-ASSET-NOT-FOUND (err u401))
(define-constant ERR-ACCESS-DENIED (err u402)) 
(define-constant ERR-ASSET-EXISTS (err u403))
(define-constant ERR-INVALID-RECIPIENT (err u404))
(define-constant ERR-UNAUTHORIZED-ACTION (err u405))
(define-constant ERR-INVALID-VALUE (err u406))
(define-constant ERR-INSUFFICIENT-PERMISSIONS (err u407))
(define-constant ERR-MALFORMED-INPUT (err u408))

;; -----------------------------
;; Storage Architecture
;; -----------------------------

;; Asset access control mapping
(define-map access-control-matrix
  { asset-id: uint, viewer: principal }
  { access-granted: bool }
)

;; Global asset counter for unique identification
(define-data-var total-assets-registered uint u0)

;; Main asset information storage
(define-map quantum-asset-vault
  { asset-id: uint }
  {
    asset-name: (string-ascii 64),
    owner: principal,
    value-rating: uint,
    creation-block: uint,
    description: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; -----------------------------
;; Internal Helper Functions
;; -----------------------------

;; Check if asset exists in vault
(define-private (asset-registered? (asset-id uint))
  (is-some (map-get? quantum-asset-vault { asset-id: asset-id }))
)

;; Validate category tag format
(define-private (valid-category-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate all category tags in list
(define-private (validate-all-tags? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter valid-category-tag? tags)) (len tags))
  )
)

;; Check string length boundaries
(define-private (check-string-limits (text (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text) min-len)
    (<= (len text) max-len)
  )
)

;; Verify ownership of asset
(define-private (verify-ownership? (asset-id uint) (owner principal))
  (match (map-get? quantum-asset-vault { asset-id: asset-id })
    asset-info (is-eq (get owner asset-info) owner)
    false
  )
)

;; Get asset value rating
(define-private (get-asset-value (asset-id uint))
  (default-to u0 
    (get value-rating 
      (map-get? quantum-asset-vault { asset-id: asset-id })
    )
  )
)

;; Increment global asset counter
(define-private (increment-asset-count)
  (let ((current-count (var-get total-assets-registered)))
    (var-set total-assets-registered (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Create new quantum asset entry
(define-public (mint-quantum-asset (name (string-ascii 64)) (rating uint) (desc (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-assets-registered) u1))
    )
    ;; Validate all inputs
    (asserts! (and (> (len name) u0) (< (len name) u65)) ERR-MALFORMED-INPUT)
    (asserts! (and (> rating u0) (< rating u1000000000)) ERR-INVALID-VALUE)
    (asserts! (and (> (len desc) u0) (< (len desc) u129)) ERR-MALFORMED-INPUT)
    (asserts! (validate-all-tags? tags) ERR-MALFORMED-INPUT)

    ;; Store asset information
    (map-insert quantum-asset-vault
      { asset-id: next-asset-id }
      {
        asset-name: name,
        owner: tx-sender,
        value-rating: rating,
        creation-block: block-height,
        description: desc,
        category-tags: tags
      }
    )

    ;; Grant initial access to creator
    (map-insert access-control-matrix
      { asset-id: next-asset-id, viewer: tx-sender }
      { access-granted: true }
    )

    ;; Update global counter
    (var-set total-assets-registered next-asset-id)
    (ok next-asset-id)
  )
)

;; Retrieve asset description
(define-public (get-asset-description (asset-id uint))
  (let
    (
      (asset-info (unwrap! (map-get? quantum-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description asset-info))
  )
)

;; Check viewer access permissions
(define-public (check-access-permission (asset-id uint) (viewer principal))
  (let
    (
      (permission-entry (map-get? access-control-matrix { asset-id: asset-id, viewer: viewer }))
    )
    (ok (is-some permission-entry))
  )
)

;; Count asset category tags
(define-public (count-asset-categories (asset-id uint))
  (let
    (
      (asset-info (unwrap! (map-get? quantum-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get category-tags asset-info)))
  )
)

;; Validate asset name format
(define-public (check-name-validity (name (string-ascii 64)))
  (ok (and (> (len name) u0) (<= (len name) u64)))
)

;; Transfer ownership of asset
(define-public (transfer-asset-ownership (asset-id uint) (new-owner principal))
  (let
    (
      (asset-info (unwrap! (map-get? quantum-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner asset-info) tx-sender) ERR-INSUFFICIENT-PERMISSIONS)

    ;; Update ownership in vault
    (map-set quantum-asset-vault
      { asset-id: asset-id }
      (merge asset-info { owner: new-owner })
    )
    (ok true)
  )
)

;; Update asset information
(define-public (modify-asset-data (asset-id uint) (new-name (string-ascii 64)) (new-rating uint) (new-desc (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (asset-info (unwrap! (map-get? quantum-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Validate permissions and inputs
    (asserts! (asset-registered? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner asset-info) tx-sender) ERR-INSUFFICIENT-PERMISSIONS)
    (asserts! (and (> (len new-name) u0) (< (len new-name) u65)) ERR-MALFORMED-INPUT)
    (asserts! (and (> new-rating u0) (< new-rating u1000000000)) ERR-INVALID-VALUE)
    (asserts! (and (> (len new-desc) u0) (< (len new-desc) u129)) ERR-MALFORMED-INPUT)
    (asserts! (validate-all-tags? new-tags) ERR-MALFORMED-INPUT)

    ;; Apply updates to vault
    (map-set quantum-asset-vault
      { asset-id: asset-id }
      (merge asset-info { 
        asset-name: new-name, 
        value-rating: new-rating, 
        description: new-desc, 
        category-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Remove asset from vault
(define-public (destroy-quantum-asset (asset-id uint))
  (let
    (
      (asset-info (unwrap! (map-get? quantum-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner asset-info) tx-sender) ERR-INSUFFICIENT-PERMISSIONS)

    ;; Remove from vault storage
    (map-delete quantum-asset-vault { asset-id: asset-id })
    (ok true)
  )
)

