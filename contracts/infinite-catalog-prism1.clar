;; infinite-catalog-prism
;; Each chronicle entry maintains complete provenance and classification data

;; Core system response codes for operation status tracking
(define-constant CHRONICLE-NOT-FOUND (err u301))
(define-constant VAULT-ADMIN-ONLY (err u307))
(define-constant CHRONICLE-EXISTS-ERROR (err u302))
(define-constant IDENTIFIER-FORMAT-ERROR (err u303))
(define-constant MEASUREMENT-RANGE-ERROR (err u304))
(define-constant AUTHORIZATION-DENIED (err u305))
(define-constant RECIPIENT-ERROR (err u306))
(define-constant ACCESS-DENIED (err u308))

;; Primary vault administrator designation
(define-constant VAULT-MASTER tx-sender)

;; System-wide chronicle entry counter for sequential numbering
(define-data-var total-chronicle-entries uint u0)

;; Chronicle metadata storage mapping
(define-map chronicle-vault-storage
  { chronicle-key: uint }
  {
    identifier: (string-ascii 64),
    creator: principal,
    measurement: uint,
    genesis-block: uint,
    metadata: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for chronicle entries
(define-map vault-access-control
  { chronicle-key: uint, accessor: principal }
  { viewing-granted: bool }
)

;; Chronicle existence verification helper
(define-private (chronicle-entry-exists (chronicle-key uint))
  (is-some (map-get? chronicle-vault-storage { chronicle-key: chronicle-key }))
)

;; Creator validation helper function
(define-private (verify-chronicle-creator (chronicle-key uint) (potential-creator principal))
  (match (map-get? chronicle-vault-storage { chronicle-key: chronicle-key })
    chronicle-data (is-eq (get creator chronicle-data) potential-creator)
    false
  )
)

;; Measurement value extraction helper
(define-private (extract-chronicle-measurement (chronicle-key uint))
  (default-to u0 
    (get measurement 
      (map-get? chronicle-vault-storage { chronicle-key: chronicle-key })
    )
  )
)

;; Individual tag validation logic
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Complete tag collection validation
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; String boundary validation utility
(define-private (check-string-boundaries (text (string-ascii 64)) (minimum uint) (maximum uint))
  (and 
    (>= (len text) minimum)
    (<= (len text) maximum)
  )
)

;; Counter increment with previous value return
(define-private (advance-chronicle-counter)
  (let ((previous-count (var-get total-chronicle-entries)))
    (var-set total-chronicle-entries (+ previous-count u1))
    (ok previous-count)
  )
)

;; Chronicle entry creation and registration
(define-public (create-chronicle-entry (identifier (string-ascii 64)) (measurement uint) (metadata (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-chronicle-key (+ (var-get total-chronicle-entries) u1))
    )
    (asserts! (and (> (len identifier) u0) (< (len identifier) u65)) IDENTIFIER-FORMAT-ERROR)
    (asserts! (and (> measurement u0) (< measurement u1000000000)) MEASUREMENT-RANGE-ERROR)
    (asserts! (and (> (len metadata) u0) (< (len metadata) u129)) IDENTIFIER-FORMAT-ERROR)
    (asserts! (validate-tag-collection tag-collection) IDENTIFIER-FORMAT-ERROR)

    (map-insert chronicle-vault-storage
      { chronicle-key: next-chronicle-key }
      {
        identifier: identifier,
        creator: tx-sender,
        measurement: measurement,
        genesis-block: block-height,
        metadata: metadata,
        tag-collection: tag-collection
      }
    )

    (map-insert vault-access-control
      { chronicle-key: next-chronicle-key, accessor: tx-sender }
      { viewing-granted: true }
    )

    (var-set total-chronicle-entries next-chronicle-key)
    (ok next-chronicle-key)
  )
)

;; Metadata retrieval for specific chronicle
(define-public (retrieve-chronicle-metadata (chronicle-key uint))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-vault-storage { chronicle-key: chronicle-key }) CHRONICLE-NOT-FOUND))
    )
    (ok (get metadata chronicle-data))
  )
)

;; Access permission verification
(define-public (check-access-rights (chronicle-key uint) (accessor principal))
  (let
    (
      (access-data (map-get? vault-access-control { chronicle-key: chronicle-key, accessor: accessor }))
    )
    (ok (is-some access-data))
  )
)

;; Tag collection size calculation
(define-public (calculate-tag-count (chronicle-key uint))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-vault-storage { chronicle-key: chronicle-key }) CHRONICLE-NOT-FOUND))
    )
    (ok (len (get tag-collection chronicle-data)))
  )
)

;; Identifier format validation
(define-public (verify-identifier-format (identifier (string-ascii 64)))
  (ok (and (> (len identifier) u0) (<= (len identifier) u64)))
)

;; Chronicle ownership transfer mechanism
(define-public (reassign-chronicle-ownership (chronicle-key uint) (new-creator principal))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-vault-storage { chronicle-key: chronicle-key }) CHRONICLE-NOT-FOUND))
    )
    (asserts! (chronicle-entry-exists chronicle-key) CHRONICLE-NOT-FOUND)
    (asserts! (is-eq (get creator chronicle-data) tx-sender) AUTHORIZATION-DENIED)

    (map-set chronicle-vault-storage
      { chronicle-key: chronicle-key }
      (merge chronicle-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Chronicle metadata modification
(define-public (update-chronicle-data (chronicle-key uint) (new-identifier (string-ascii 64)) (new-measurement uint) (new-metadata (string-ascii 128)) (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-vault-storage { chronicle-key: chronicle-key }) CHRONICLE-NOT-FOUND))
    )
    (asserts! (chronicle-entry-exists chronicle-key) CHRONICLE-NOT-FOUND)
    (asserts! (is-eq (get creator chronicle-data) tx-sender) AUTHORIZATION-DENIED)
    (asserts! (and (> (len new-identifier) u0) (< (len new-identifier) u65)) IDENTIFIER-FORMAT-ERROR)
    (asserts! (and (> new-measurement u0) (< new-measurement u1000000000)) MEASUREMENT-RANGE-ERROR)
    (asserts! (and (> (len new-metadata) u0) (< (len new-metadata) u129)) IDENTIFIER-FORMAT-ERROR)
    (asserts! (validate-tag-collection new-tag-collection) IDENTIFIER-FORMAT-ERROR)

    (map-set chronicle-vault-storage
      { chronicle-key: chronicle-key }
      (merge chronicle-data { 
        identifier: new-identifier, 
        measurement: new-measurement, 
        metadata: new-metadata, 
        tag-collection: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Chronicle entry removal from vault
(define-public (purge-chronicle-entry (chronicle-key uint))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-vault-storage { chronicle-key: chronicle-key }) CHRONICLE-NOT-FOUND))
    )
    (asserts! (chronicle-entry-exists chronicle-key) CHRONICLE-NOT-FOUND)
    (asserts! (is-eq (get creator chronicle-data) tx-sender) AUTHORIZATION-DENIED)

    (map-delete chronicle-vault-storage { chronicle-key: chronicle-key })
    (ok true)
  )
)

