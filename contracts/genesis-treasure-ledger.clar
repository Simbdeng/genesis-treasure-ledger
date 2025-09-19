;; genesis-treasure-ledger

;; -----------------------------
;; CORE SYSTEM CONSTANTS
;; -----------------------------
(define-constant ORCHESTRATOR-PRINCIPAL tx-sender)

;; System response error codes
(define-constant ERR-VAULT-ENTRY-NOT-FOUND (err u301))
(define-constant ERR-VAULT-ENTRY-DUPLICATE (err u302))
(define-constant ERR-INVALID-LABEL-STRUCTURE (err u303))
(define-constant ERR-INVALID-SCALE-VALUE (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-INVALID-TARGET-ADDRESS (err u306))
(define-constant ERR-ORCHESTRATOR-ONLY (err u307))
(define-constant ERR-VIEW-PERMISSION-DENIED (err u308))

;; -----------------------------
;; STATE VARIABLES AND DATA MAPS
;; -----------------------------
;; Global counter tracking total vault entries
(define-data-var vault-entry-sequence uint u0)

;; Core data structure for vault entries
(define-map quantum-vault-storage
  { vault-id: uint }
  {
    label: (string-ascii 64),
    originator: principal,
    scale: uint,
    genesis-height: uint,
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for vault entries
(define-map access-control-matrix
  { vault-id: uint, accessor: principal }
  { view-granted: bool }
)

;; -----------------------------
;; INTERNAL HELPER FUNCTIONS
;; -----------------------------

;; Validates if a vault entry exists in storage
(define-private (vault-entry-exists (vault-id uint))
  (is-some (map-get? quantum-vault-storage { vault-id: vault-id }))
)

;; Confirms originator ownership of vault entry
(define-private (confirm-originator-authority (vault-id uint) (originator principal))
  (match (map-get? quantum-vault-storage { vault-id: vault-id })
    entry-data (is-eq (get originator entry-data) originator)
    false
  )
)

;; Extracts scale value from vault entry
(define-private (extract-vault-scale (vault-id uint))
  (default-to u0 
    (get scale 
      (map-get? quantum-vault-storage { vault-id: vault-id })
    )
  )
)

;; Validates individual tag format compliance
(define-private (validate-tag-format (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Performs comprehensive tag collection validation
(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-tag-format tags)) (len tags))
  )
)

;; Validates string length within specified bounds
(define-private (validate-string-bounds (text (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len text) min-length)
    (<= (len text) max-length)
  )
)

;; Advances sequence counter and returns previous value
(define-private (advance-sequence-counter)
  (let ((current-sequence (var-get vault-entry-sequence)))
    (var-set vault-entry-sequence (+ current-sequence u1))
    (ok current-sequence)
  )
)

;; -----------------------------
;; PUBLIC INTERFACE OPERATIONS
;; -----------------------------

;; Creates new vault entry with comprehensive validation
(define-public (create-vault-entry (label (string-ascii 64)) (scale uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-vault-id (+ (var-get vault-entry-sequence) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len label) u0) (< (len label) u65)) ERR-INVALID-LABEL-STRUCTURE)
    (asserts! (and (> scale u0) (< scale u1000000000)) ERR-INVALID-SCALE-VALUE)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-LABEL-STRUCTURE)
    (asserts! (validate-tag-collection tags) ERR-INVALID-LABEL-STRUCTURE)

    ;; Store vault entry data
    (map-insert quantum-vault-storage
      { vault-id: next-vault-id }
      {
        label: label,
        originator: tx-sender,
        scale: scale,
        genesis-height: block-height,
        description: description,
        tags: tags
      }
    )

    ;; Grant initial access to originator
    (map-insert access-control-matrix
      { vault-id: next-vault-id, accessor: tx-sender }
      { view-granted: true }
    )

    ;; Update sequence counter
    (var-set vault-entry-sequence next-vault-id)
    (ok next-vault-id)
  )
)

;; Retrieves vault entry description with existence validation
(define-public (get-vault-description (vault-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { vault-id: vault-id }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    (ok (get description entry-data))
  )
)

;; Checks access permissions for specified vault and accessor
(define-public (check-access-rights (vault-id uint) (accessor principal))
  (let
    (
      (access-data (map-get? access-control-matrix { vault-id: vault-id, accessor: accessor }))
    )
    (ok (is-some access-data))
  )
)

;; Counts total tags assigned to vault entry
(define-public (calculate-tag-count (vault-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { vault-id: vault-id }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    (ok (len (get tags entry-data)))
  )
)

;; Validates label format against system constraints
(define-public (verify-label-compliance (label (string-ascii 64)))
  (ok (and (> (len label) u0) (<= (len label) u64)))
)

;; Transfers vault entry ownership to new originator
(define-public (transfer-vault-ownership (vault-id uint) (new-originator principal))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { vault-id: vault-id }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    (asserts! (vault-entry-exists vault-id) ERR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get originator entry-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Update originator in vault storage
    (map-set quantum-vault-storage
      { vault-id: vault-id }
      (merge entry-data { originator: new-originator })
    )
    (ok true)
  )
)

;; Modifies existing vault entry with complete validation
(define-public (update-vault-metadata (vault-id uint) (new-label (string-ascii 64)) (new-scale uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { vault-id: vault-id }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    ;; Authority and validation checks
    (asserts! (vault-entry-exists vault-id) ERR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get originator entry-data) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (and (> (len new-label) u0) (< (len new-label) u65)) ERR-INVALID-LABEL-STRUCTURE)
    (asserts! (and (> new-scale u0) (< new-scale u1000000000)) ERR-INVALID-SCALE-VALUE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-LABEL-STRUCTURE)
    (asserts! (validate-tag-collection new-tags) ERR-INVALID-LABEL-STRUCTURE)

    ;; Apply metadata updates
    (map-set quantum-vault-storage
      { vault-id: vault-id }
      (merge entry-data { 
        label: new-label, 
        scale: new-scale, 
        description: new-description, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Permanently removes vault entry from storage
(define-public (delete-vault-entry (vault-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { vault-id: vault-id }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    (asserts! (vault-entry-exists vault-id) ERR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get originator entry-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Remove entry from quantum vault storage
    (map-delete quantum-vault-storage { vault-id: vault-id })
    (ok true)
  )
)

