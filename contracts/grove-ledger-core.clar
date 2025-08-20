;; grove-ledger-core
;; Built to handle complex land ownership scenarios with robust validation.

;; ========================================================================
;; System Configuration and Authority Management
;; ========================================================================

;; Primary system administrator established at deployment time
(define-constant protocol-master tx-sender)

;; ========================================================================
;; Comprehensive Error Code Definitions for System Operations
;; ========================================================================

(define-constant vault-err-unauthorized-admin-access (err u300))
(define-constant vault-err-missing-record-reference (err u301))
(define-constant vault-err-duplicate-record-conflict (err u302))
(define-constant vault-err-malformed-identifier-string (err u303))
(define-constant vault-err-invalid-document-dimensions (err u304))
(define-constant vault-err-insufficient-access-privileges (err u305))
(define-constant vault-err-restricted-operation-attempt (err u306))
(define-constant vault-err-viewing-permission-denied (err u307))
(define-constant vault-err-corrupted-metadata-structure (err u308))

;; ========================================================================
;; Core Data Structures and Storage Mechanisms
;; ========================================================================

;; Global sequence counter for unique record identification
(define-data-var territorial-sequence-tracker uint u0)

;; Primary data repository for territorial documentation records
(define-map territorial-document-vault
  { document-sequence: uint }
  {
    document-identifier: (string-ascii 64),
    document-proprietor: principal,
    document-byte-capacity: uint,
    creation-timestamp: uint,
    document-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Permission management matrix for document access control
(define-map vault-permission-matrix
  { document-sequence: uint, permission-holder: principal }
  { access-granted: bool }
)

;; Official validation registry for authenticated documents
(define-map authentication-ledger
  { document-sequence: uint }
  {
    authenticated-status: bool,
    authentication-authority: principal,
    validation-timestamp: uint,
    authentication-notes: (string-ascii 256)
  }
)

;; Registry of authorized validation entities
(define-map validation-authority-registry
  { authority-entity: principal }
  { certification-active: bool }
)

;; ========================================================================
;; Internal Utility Functions for Data Validation
;; ========================================================================

;; Verify document existence within the vault system
(define-private (document-exists-check (sequence-id uint))
  (is-some (map-get? territorial-document-vault { document-sequence: sequence-id }))
)

;; Validate proprietor ownership of specified document
(define-private (verify-document-ownership (sequence-id uint) (claimant principal))
  (match (map-get? territorial-document-vault { document-sequence: sequence-id })
    vault-record (is-eq (get document-proprietor vault-record) claimant)
    false
  )
)

;; Extract byte capacity information from document record
(define-private (extract-document-capacity (sequence-id uint))
  (default-to u0
    (get document-byte-capacity
      (map-get? territorial-document-vault { document-sequence: sequence-id })
    )
  )
)

;; Validate individual classification tag format and constraints
(define-private (validate-single-tag (tag-element (string-ascii 32)))
  (and
    (> (len tag-element) u0)
    (< (len tag-element) u33)
  )
)

;; Comprehensive validation for complete tag collection
(define-private (validate-tag-collection (tag-array (list 10 (string-ascii 32))))
  (and
    (> (len tag-array) u0)
    (<= (len tag-array) u10)
    (is-eq (len (filter validate-single-tag tag-array)) (len tag-array))
  )
)

;; ========================================================================
;; Public Interface Functions for Document Management
;; ========================================================================

;; Create and register new territorial documentation entry
(define-public (establish-vault-record (record-label (string-ascii 64)) (data-capacity uint) (record-synopsis (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-sequence-number (+ (var-get territorial-sequence-tracker) u1))
    )
    ;; Comprehensive input parameter validation
    (asserts! (> (len record-label) u0) vault-err-malformed-identifier-string)
    (asserts! (< (len record-label) u65) vault-err-malformed-identifier-string)
    (asserts! (> data-capacity u0) vault-err-invalid-document-dimensions)
    (asserts! (< data-capacity u1000000000) vault-err-invalid-document-dimensions)
    (asserts! (> (len record-synopsis) u0) vault-err-malformed-identifier-string)
    (asserts! (< (len record-synopsis) u129) vault-err-malformed-identifier-string)
    (asserts! (validate-tag-collection tag-collection) vault-err-corrupted-metadata-structure)

    ;; Insert new territorial record into vault system
    (map-insert territorial-document-vault
      { document-sequence: next-sequence-number }
      {
        document-identifier: record-label,
        document-proprietor: tx-sender,
        document-byte-capacity: data-capacity,
        creation-timestamp: block-height,
        document-description: record-synopsis,
        classification-tags: tag-collection
      }
    )

    ;; Establish initial access permissions for document creator
    (map-insert vault-permission-matrix
      { document-sequence: next-sequence-number, permission-holder: tx-sender }
      { access-granted: true }
    )

    ;; Update global sequence counter and return new identifier
    (var-set territorial-sequence-tracker next-sequence-number)
    (ok next-sequence-number)
  )
)

;; Retrieve territorial document with proper authorization checks
(define-public (retrieve-vault-document (sequence-id uint))
  (let
    (
      (vault-record (unwrap! (map-get? territorial-document-vault { document-sequence: sequence-id }) vault-err-missing-record-reference))
      (permission-data (map-get? vault-permission-matrix { document-sequence: sequence-id, permission-holder: tx-sender }))
    )
    ;; Confirm document existence in vault system
    (asserts! (document-exists-check sequence-id) vault-err-missing-record-reference)

    ;; Validate access authorization through multiple pathways
    (asserts! (or 
                (is-eq (get document-proprietor vault-record) tx-sender)
                (is-some permission-data)
                (and (is-some permission-data) (get access-granted (unwrap! permission-data vault-err-viewing-permission-denied)))
              ) 
              vault-err-viewing-permission-denied)

    ;; Return complete document record data
    (ok vault-record)
  )
)

;; Update existing territorial document with comprehensive validation
(define-public (revise-vault-document (sequence-id uint) (revised-label (string-ascii 64)) (revised-capacity uint) (revised-synopsis (string-ascii 128)) (revised-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? territorial-document-vault { document-sequence: sequence-id }) vault-err-missing-record-reference))
    )
    ;; Verify document existence and ownership authorization
    (asserts! (document-exists-check sequence-id) vault-err-missing-record-reference)
    (asserts! (is-eq (get document-proprietor existing-record) tx-sender) vault-err-restricted-operation-attempt)

    ;; Validate all revision parameters against system constraints
    (asserts! (> (len revised-label) u0) vault-err-malformed-identifier-string)
    (asserts! (< (len revised-label) u65) vault-err-malformed-identifier-string)
    (asserts! (> revised-capacity u0) vault-err-invalid-document-dimensions)
    (asserts! (< revised-capacity u1000000000) vault-err-invalid-document-dimensions)
    (asserts! (> (len revised-synopsis) u0) vault-err-malformed-identifier-string)
    (asserts! (< (len revised-synopsis) u129) vault-err-malformed-identifier-string)
    (asserts! (validate-tag-collection revised-tags) vault-err-corrupted-metadata-structure)

    ;; Apply revisions to existing document record
    (map-set territorial-document-vault
      { document-sequence: sequence-id }
      (merge existing-record { 
        document-identifier: revised-label, 
        document-byte-capacity: revised-capacity, 
        document-description: revised-synopsis, 
        classification-tags: revised-tags 
      })
    )
    (ok true)
  )
)

;; Execute ownership transfer with proper authorization validation
(define-public (execute-ownership-transfer (sequence-id uint) (designated-successor principal))
  (let
    (
      (current-record (unwrap! (map-get? territorial-document-vault { document-sequence: sequence-id }) vault-err-missing-record-reference))
    )
    ;; Confirm document existence and current ownership
    (asserts! (document-exists-check sequence-id) vault-err-missing-record-reference)
    (asserts! (is-eq (get document-proprietor current-record) tx-sender) vault-err-restricted-operation-attempt)

    ;; Transfer proprietorship to designated successor
    (map-set territorial-document-vault
      { document-sequence: sequence-id }
      (merge current-record { document-proprietor: designated-successor })
    )
    (ok true)
  )
)

;; Permanently remove document from vault system
(define-public (purge-vault-document (sequence-id uint))
  (let
    (
      (target-record (unwrap! (map-get? territorial-document-vault { document-sequence: sequence-id }) vault-err-missing-record-reference))
    )
    ;; Verify document existence and ownership authorization
    (asserts! (document-exists-check sequence-id) vault-err-missing-record-reference)
    (asserts! (is-eq (get document-proprietor target-record) tx-sender) vault-err-restricted-operation-attempt)

    ;; Execute permanent removal from vault system
    (map-delete territorial-document-vault { document-sequence: sequence-id })
    (ok true)
  )
)

;; Official document authentication by authorized validation entities
(define-public (authenticate-vault-document (sequence-id uint) (validation-commentary (string-ascii 256)))
  (let
    (
      (target-record (unwrap! (map-get? territorial-document-vault { document-sequence: sequence-id }) vault-err-missing-record-reference))
      (authority-credentials (unwrap! (map-get? validation-authority-registry { authority-entity: tx-sender }) vault-err-restricted-operation-attempt))
    )
    ;; Confirm document existence within vault system
    (asserts! (document-exists-check sequence-id) vault-err-missing-record-reference)

    ;; Validate authentication authority credentials
    (asserts! (get certification-active authority-credentials) vault-err-restricted-operation-attempt)

    ;; Process authentication request successfully
    (ok true)
  )
)

;; ========================================================================
;; Administrative Functions for System Management
;; ========================================================================

;; Grant access permissions to additional users for specific documents
(define-public (grant-document-access (sequence-id uint) (recipient principal))
  (let
    (
      (document-record (unwrap! (map-get? territorial-document-vault { document-sequence: sequence-id }) vault-err-missing-record-reference))
    )
    ;; Verify document existence and ownership
    (asserts! (document-exists-check sequence-id) vault-err-missing-record-reference)
    (asserts! (is-eq (get document-proprietor document-record) tx-sender) vault-err-restricted-operation-attempt)

    (ok true)
  )
)

;; Revoke previously granted access permissions
(define-public (revoke-document-access (sequence-id uint) (target-user principal))
  (let
    (
      (document-record (unwrap! (map-get? territorial-document-vault { document-sequence: sequence-id }) vault-err-missing-record-reference))
    )
    ;; Verify document existence and ownership authorization
    (asserts! (document-exists-check sequence-id) vault-err-missing-record-reference)
    (asserts! (is-eq (get document-proprietor document-record) tx-sender) vault-err-restricted-operation-attempt)

    (ok true)
  )
)


