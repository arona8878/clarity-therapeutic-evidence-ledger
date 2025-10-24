;; therapeutic-evidence-ledger

;; Primary storage structure for clinical documentation
(define-map clinical-documentation-vault
  { documentation-identifier: uint }
  {
    subject-reference: (string-ascii 64),
    supervising-practitioner: principal,
    content-volume: uint,
    timestamp-height: uint,
    diagnostic-summary: (string-ascii 128),
    metadata-labels: (list 10 (string-ascii 32))
  }
)

;; Permission management structure
(define-map clearance-registry
  { documentation-identifier: uint, requesting-principal: principal }
  { clearance-granted: bool }
)

;; Response status identifiers
(define-constant STATUS_ENTRY_MISSING (err u401))
(define-constant STATUS_ENTRY_EXISTS (err u402))
(define-constant STATUS_SIZE_VIOLATION (err u403))
(define-constant STATUS_RANGE_VIOLATION (err u404))
(define-constant STATUS_PERMISSION_DENIED (err u405))
(define-constant STATUS_PRACTITIONER_INVALID (err u406))
(define-constant STATUS_RESTRICTED_OPERATION (err u400))
(define-constant STATUS_LABEL_INVALID (err u407))
(define-constant STATUS_CLEARANCE_INSUFFICIENT (err u408))

;; System overseer principal
(define-constant system-overseer tx-sender)

;; Repository entry counter
(define-data-var entry-sequence-number uint u0)


;; Validation helper for metadata label structure
(define-private (metadata-label-structure-valid? (single-label (string-ascii 32)))
  (and 
    (> (len single-label) u0)
    (< (len single-label) u33)
  )
)

;; Validation orchestrator for label collections
(define-private (orchestrate-label-validation (label-collection (list 10 (string-ascii 32))))
  (and
    (> (len label-collection) u0)
    (<= (len label-collection) u10)
    (is-eq (len (filter metadata-label-structure-valid? label-collection)) (len label-collection))
  )
)

;; Existence verification utility
(define-private (vault-entry-exists? (documentation-identifier uint))
  (is-some (map-get? clinical-documentation-vault { documentation-identifier: documentation-identifier }))
)

;; Authority verification utility
(define-private (practitioner-has-authority? (documentation-identifier uint) (practitioner-principal principal))
  (match (map-get? clinical-documentation-vault { documentation-identifier: documentation-identifier })
    vault-entry (is-eq (get supervising-practitioner vault-entry) practitioner-principal)
    false
  )
)

;; Volume extraction utility
(define-private (extract-content-volume (documentation-identifier uint))
  (default-to u0
    (get content-volume
      (map-get? clinical-documentation-vault { documentation-identifier: documentation-identifier })
    )
  )
)

;; Authority enumeration helper
(define-private (enumerate-practitioner-authority (documentation-identifier uint) (accumulator-value uint))
  (match (map-get? clinical-documentation-vault { documentation-identifier: documentation-identifier })
    vault-entry
      (if (is-eq (get supervising-practitioner vault-entry) tx-sender)
        (+ accumulator-value u1)
        accumulator-value
      )
    accumulator-value
  )
)

;; Primary entry creation operation
(define-public (establish-clinical-documentation 
  (subject-reference (string-ascii 64))
  (content-volume uint)
  (diagnostic-summary (string-ascii 128))
  (metadata-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (next-documentation-identifier (+ (var-get entry-sequence-number) u1))
    )
    (asserts! (> (len subject-reference) u0) STATUS_SIZE_VIOLATION)
    (asserts! (< (len subject-reference) u65) STATUS_SIZE_VIOLATION)
    (asserts! (> content-volume u0) STATUS_RANGE_VIOLATION)
    (asserts! (< content-volume u1000000000) STATUS_RANGE_VIOLATION)
    (asserts! (> (len diagnostic-summary) u0) STATUS_SIZE_VIOLATION)
    (asserts! (< (len diagnostic-summary) u129) STATUS_SIZE_VIOLATION)
    (asserts! (orchestrate-label-validation metadata-labels) STATUS_LABEL_INVALID)

    (map-insert clinical-documentation-vault
      { documentation-identifier: next-documentation-identifier }
      {
        subject-reference: subject-reference,
        supervising-practitioner: tx-sender,
        content-volume: content-volume,
        timestamp-height: block-height,
        diagnostic-summary: diagnostic-summary,
        metadata-labels: metadata-labels
      }
    )

    (map-insert clearance-registry
      { documentation-identifier: next-documentation-identifier, requesting-principal: tx-sender }
      { clearance-granted: true }
    )

    (var-set entry-sequence-number next-documentation-identifier)
    (ok next-documentation-identifier)
  )
)

;; Ownership reassignment operation
(define-public (reassign-documentation-ownership (documentation-identifier uint) (successor-practitioner-principal principal))
  (let
    (
      (present-vault-entry (unwrap! (map-get? clinical-documentation-vault { documentation-identifier: documentation-identifier }) STATUS_ENTRY_MISSING))
    )
    (asserts! (vault-entry-exists? documentation-identifier) STATUS_ENTRY_MISSING)
    (asserts! (is-eq (get supervising-practitioner present-vault-entry) tx-sender) STATUS_PERMISSION_DENIED)

    (map-set clinical-documentation-vault
      { documentation-identifier: documentation-identifier }
      (merge present-vault-entry { supervising-practitioner: successor-practitioner-principal })
    )
    (ok true)
  )
)

;; Entry modification operation
(define-public (revise-clinical-documentation 
  (documentation-identifier uint)
  (revised-subject-reference (string-ascii 64))
  (revised-content-volume uint)
  (revised-diagnostic-summary (string-ascii 128))
  (revised-metadata-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (present-vault-entry (unwrap! (map-get? clinical-documentation-vault { documentation-identifier: documentation-identifier }) STATUS_ENTRY_MISSING))
    )
    (asserts! (vault-entry-exists? documentation-identifier) STATUS_ENTRY_MISSING)
    (asserts! (is-eq (get supervising-practitioner present-vault-entry) tx-sender) STATUS_PERMISSION_DENIED)
    (asserts! (> (len revised-subject-reference) u0) STATUS_SIZE_VIOLATION)
    (asserts! (< (len revised-subject-reference) u65) STATUS_SIZE_VIOLATION)
    (asserts! (> revised-content-volume u0) STATUS_RANGE_VIOLATION)
    (asserts! (< revised-content-volume u1000000000) STATUS_RANGE_VIOLATION)
    (asserts! (> (len revised-diagnostic-summary) u0) STATUS_SIZE_VIOLATION)
    (asserts! (< (len revised-diagnostic-summary) u129) STATUS_SIZE_VIOLATION)
    (asserts! (orchestrate-label-validation revised-metadata-labels) STATUS_LABEL_INVALID)

    (map-set clinical-documentation-vault
      { documentation-identifier: documentation-identifier }
      (merge present-vault-entry { 
        subject-reference: revised-subject-reference, 
        content-volume: revised-content-volume, 
        diagnostic-summary: revised-diagnostic-summary, 
        metadata-labels: revised-metadata-labels 
      })
    )
    (ok true)
  )
)

;; Clearance conferral operation
(define-public (confer-documentation-clearance (documentation-identifier uint) (recipient-principal principal))
  (let
    (
      (vault-entry (unwrap! (map-get? clinical-documentation-vault { documentation-identifier: documentation-identifier }) STATUS_ENTRY_MISSING))
    )
    (asserts! (is-eq (get supervising-practitioner vault-entry) tx-sender) STATUS_PERMISSION_DENIED)

    (ok true)
  )
)

;; Integrity validation operation with enhanced verification
(define-public (validate-documentation-integrity (documentation-identifier uint) (anticipated-volume uint) (anticipated-practitioner principal))
  (let
    (
      (vault-entry (unwrap! (map-get? clinical-documentation-vault { documentation-identifier: documentation-identifier }) STATUS_ENTRY_MISSING))
      (observed-volume (get content-volume vault-entry))
      (observed-practitioner (get supervising-practitioner vault-entry))
      (recorded-timestamp (get timestamp-height vault-entry))
    )
    (asserts! (vault-entry-exists? documentation-identifier) STATUS_ENTRY_MISSING)
    (asserts! (> anticipated-volume u0) STATUS_RANGE_VIOLATION)
    (asserts! (< anticipated-volume u1000000000) STATUS_RANGE_VIOLATION)

    (asserts! (is-eq observed-volume anticipated-volume) STATUS_RANGE_VIOLATION)
    (asserts! (is-eq observed-practitioner anticipated-practitioner) STATUS_PRACTITIONER_INVALID)
    (asserts! (>= recorded-timestamp u1) STATUS_SIZE_VIOLATION)

    (asserts! (or 
      (is-eq tx-sender observed-practitioner)
      (is-some (map-get? clearance-registry { documentation-identifier: documentation-identifier, requesting-principal: tx-sender }))
    ) STATUS_PERMISSION_DENIED)

    (ok {
      verified: true,
      magnitude: observed-volume,
      physician: observed-practitioner,
      creation-block: recorded-timestamp
    })
  )
)

;; Authority validation operation with threshold enforcement
(define-public (validate-practitioner-credentials 
  (practitioner-principal principal) 
  (documentation-identifier-set (list 10 uint))
  (threshold-requirement uint)
)
  (let
    (
      (credential-count (fold enumerate-practitioner-authority documentation-identifier-set u0))
      (evaluation-total (len documentation-identifier-set))
    )
    (asserts! (> (len documentation-identifier-set) u0) STATUS_SIZE_VIOLATION)
    (asserts! (<= (len documentation-identifier-set) u10) STATUS_SIZE_VIOLATION)
    (asserts! (> threshold-requirement u0) STATUS_RANGE_VIOLATION)
    (asserts! (<= threshold-requirement (len documentation-identifier-set)) STATUS_RANGE_VIOLATION)

    (asserts! (or
      (is-eq tx-sender practitioner-principal)
      (is-eq tx-sender system-overseer)
    ) STATUS_PERMISSION_DENIED)

    (asserts! (>= credential-count threshold-requirement) STATUS_PRACTITIONER_INVALID)

    (ok {
      physician: practitioner-principal,
      authorized-records: credential-count,
      total-records-checked: evaluation-total,
      authority-percentage: (/ (* credential-count u100) evaluation-total),
      validation-block: block-height
    })
  )
)

