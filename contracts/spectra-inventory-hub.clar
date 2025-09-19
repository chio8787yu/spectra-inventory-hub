;; spectra-inventory-hub

;; System administrator principal designation
(define-constant VAULT-MASTER-PRINCIPAL tx-sender)

;; Error response constants for protocol operations
(define-constant ERROR-VAULT-ENTRY-EXISTS (err u302))
(define-constant ERROR-INVALID-VAULT-NAME (err u303))
(define-constant ERROR-INVALID-SPECTRAL-DIMENSIONS (err u304))
(define-constant ERROR-ACCESS-FORBIDDEN (err u305))
(define-constant ERROR-INVALID-RECIPIENT (err u306))
(define-constant ERROR-MASTER-OPERATION-RESTRICTED (err u307))
(define-constant ERROR-VAULT-ENTRY-NOT-FOUND (err u301))
(define-constant ERROR-SPECTRAL-ACCESS-DENIED (err u308))

;; Tracking total vault entries in the registry
(define-data-var global-vault-sequence uint u0)

;; Primary vault registry storage map
(define-map vault-registry-ledger
  { vault-sequence-id: uint }
  {
    designation: (string-ascii 64),
    originator: principal,
    spectral-magnitude: uint,
    creation-epoch: uint,
    descriptive-metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Spectral viewing access control mapping
(define-map spectral-access-matrix
  { vault-sequence-id: uint, observer: principal }
  { access-granted: bool }
)

;; =========================================
;; Internal Validation and Utility Functions
;; =========================================

;; Verifies existence of vault entry in registry
(define-private (vault-entry-exists? (vault-sequence-id uint))
  (is-some (map-get? vault-registry-ledger { vault-sequence-id: vault-sequence-id }))
)

;; Validates category classification requirements
(define-private (validate-classification-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Confirms caller is the original vault creator
(define-private (is-vault-originator? (vault-sequence-id uint) (caller principal))
  (match (map-get? vault-registry-ledger { vault-sequence-id: vault-sequence-id })
    entry-data (is-eq (get originator entry-data) caller)
    false
  )
)

;; Validates comprehensive tag requirements
(define-private (validate-all-classification-tags? (classification-tags (list 10 (string-ascii 32))))
  (and
    (> (len classification-tags) u0)
    (<= (len classification-tags) u10)
    (is-eq (len (filter validate-classification-tag? classification-tags)) (len classification-tags))
  )
)

;; Extracts spectral dimensions from vault entry
(define-private (extract-spectral-magnitude (vault-sequence-id uint))
  (default-to u0 
    (get spectral-magnitude 
      (map-get? vault-registry-ledger { vault-sequence-id: vault-sequence-id })
    )
  )
)

;; Increments global sequence counter and returns previous value
(define-private (increment-vault-sequence)
  (let ((current-sequence (var-get global-vault-sequence)))
    (var-set global-vault-sequence (+ current-sequence u1))
    (ok current-sequence)
  )
)

;; Validates string field length constraints
(define-private (validate-string-boundaries (text-input (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and 
    (>= (len text-input) min-bound)
    (<= (len text-input) max-bound)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Creates new vault entry in the registry system
(define-public (establish-vault-entry (designation (string-ascii 64)) (spectral-magnitude uint) (descriptive-metadata (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-vault-id (+ (var-get global-vault-sequence) u1))
    )
    ;; Comprehensive input validation checks
    (asserts! (and (> (len designation) u0) (< (len designation) u65)) ERROR-INVALID-VAULT-NAME)
    (asserts! (and (> spectral-magnitude u0) (< spectral-magnitude u1000000000)) ERROR-INVALID-SPECTRAL-DIMENSIONS)
    (asserts! (and (> (len descriptive-metadata) u0) (< (len descriptive-metadata) u129)) ERROR-INVALID-VAULT-NAME)
    (asserts! (validate-all-classification-tags? classification-tags) ERROR-INVALID-VAULT-NAME)

    ;; Insert new vault entry into registry
    (map-insert vault-registry-ledger
      { vault-sequence-id: next-vault-id }
      {
        designation: designation,
        originator: tx-sender,
        spectral-magnitude: spectral-magnitude,
        creation-epoch: block-height,
        descriptive-metadata: descriptive-metadata,
        classification-tags: classification-tags
      }
    )

    ;; Establish default access permissions for originator
    (map-insert spectral-access-matrix
      { vault-sequence-id: next-vault-id, observer: tx-sender }
      { access-granted: true }
    )

    ;; Update global sequence counter
    (var-set global-vault-sequence next-vault-id)
    (ok next-vault-id)
  )
)

;; Validates vault designation compliance with system requirements
(define-public (validate-designation-format (designation (string-ascii 64)))
  (ok (and (> (len designation) u0) (<= (len designation) u64)))
)

;; Retrieves descriptive metadata for specified vault entry
(define-public (fetch-vault-metadata (vault-sequence-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? vault-registry-ledger { vault-sequence-id: vault-sequence-id }) ERROR-VAULT-ENTRY-NOT-FOUND))
    )
    (ok (get descriptive-metadata entry-data))
  )
)

;; Verifies spectral access permissions for observer
(define-public (confirm-spectral-access (vault-sequence-id uint) (observer principal))
  (let
    (
      (access-status (map-get? spectral-access-matrix { vault-sequence-id: vault-sequence-id, observer: observer }))
    )
    (ok (is-some access-status))
  )
)

;; Counts classification tags associated with vault entry
(define-public (enumerate-classification-tags (vault-sequence-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? vault-registry-ledger { vault-sequence-id: vault-sequence-id }) ERROR-VAULT-ENTRY-NOT-FOUND))
    )
    (ok (len (get classification-tags entry-data)))
  )
)

;; Transfers vault ownership to designated recipient
(define-public (transfer-vault-ownership (vault-sequence-id uint) (new-originator principal))
  (let
    (
      (entry-data (unwrap! (map-get? vault-registry-ledger { vault-sequence-id: vault-sequence-id }) ERROR-VAULT-ENTRY-NOT-FOUND))
    )
    (asserts! (vault-entry-exists? vault-sequence-id) ERROR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get originator entry-data) tx-sender) ERROR-ACCESS-FORBIDDEN)

    ;; Execute ownership transfer operation
    (map-set vault-registry-ledger
      { vault-sequence-id: vault-sequence-id }
      (merge entry-data { originator: new-originator })
    )
    (ok true)
  )
)

;; Removes vault entry from registry permanently
(define-public (eradicate-vault-entry (vault-sequence-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? vault-registry-ledger { vault-sequence-id: vault-sequence-id }) ERROR-VAULT-ENTRY-NOT-FOUND))
    )
    (asserts! (vault-entry-exists? vault-sequence-id) ERROR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get originator entry-data) tx-sender) ERROR-ACCESS-FORBIDDEN)

    ;; Execute permanent removal from registry
    (map-delete vault-registry-ledger { vault-sequence-id: vault-sequence-id })
    (ok true)
  )
)

;; Comprehensive vault entry modification operation
(define-public (reconfigure-vault-parameters (vault-sequence-id uint) (revised-designation (string-ascii 64)) (revised-spectral-magnitude uint) (revised-metadata (string-ascii 128)) (revised-classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? vault-registry-ledger { vault-sequence-id: vault-sequence-id }) ERROR-VAULT-ENTRY-NOT-FOUND))
    )
    ;; Authorization and validation procedures
    (asserts! (vault-entry-exists? vault-sequence-id) ERROR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get originator entry-data) tx-sender) ERROR-ACCESS-FORBIDDEN)
    (asserts! (and (> (len revised-designation) u0) (< (len revised-designation) u65)) ERROR-INVALID-VAULT-NAME)
    (asserts! (and (> revised-spectral-magnitude u0) (< revised-spectral-magnitude u1000000000)) ERROR-INVALID-SPECTRAL-DIMENSIONS)
    (asserts! (and (> (len revised-metadata) u0) (< (len revised-metadata) u129)) ERROR-INVALID-VAULT-NAME)
    (asserts! (validate-all-classification-tags? revised-classification-tags) ERROR-INVALID-VAULT-NAME)

    ;; Execute comprehensive parameter updates
    (map-set vault-registry-ledger
      { vault-sequence-id: vault-sequence-id }
      (merge entry-data { 
        designation: revised-designation, 
        spectral-magnitude: revised-spectral-magnitude, 
        descriptive-metadata: revised-metadata, 
        classification-tags: revised-classification-tags 
      })
    )
    (ok true)
  )
)

