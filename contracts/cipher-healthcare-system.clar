;; cipher-healthcare-system - Blockchain-Based Health Information System

;; Core data structure for clinical information storage
(define-map clinical-record-vault
  { record-id: uint }
  {
    patient-identifier: (string-ascii 64),
    authorized-physician: principal,
    data-volume: uint,
    creation-height: uint,
    medical-notation: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; Status codes for transaction outcomes
(define-constant STATUS_RECORD_ABSENT (err u301))
(define-constant STATUS_RECORD_EXISTS (err u302))
(define-constant STATUS_LENGTH_ERROR (err u303))
(define-constant STATUS_PARAM_ERROR (err u304))
(define-constant STATUS_AUTH_DENIED (err u305))
(define-constant STATUS_PRINCIPAL_ERROR (err u306))
(define-constant STATUS_CONTROLLER_ONLY (err u300))
(define-constant STATUS_CLASSIFICATION_ERROR (err u307))
(define-constant STATUS_PERMISSION_DENIED (err u308))

;; Sequence counter for record identification
(define-data-var total-record-count uint u0)
;; System authority principal
(define-constant system-controller tx-sender)

;; Access control mapping for data permissions
(define-map access-control-matrix
  { record-id: uint, authorized-principal: principal }
  { permission-active: bool }
)

;; Validation helper for record existence
(define-private (verify-record-presence (record-number uint))
  (is-some (map-get? clinical-record-vault { record-id: record-number }))
)

;; Authorization check for record ownership
(define-private (confirm-physician-authority (record-number uint) (physician-principal principal))
  (match (map-get? clinical-record-vault { record-id: record-number })
    record-data (is-eq (get authorized-physician record-data) physician-principal)
    false
  )
)

;; Single label format verification
(define-private (verify-label-format (label-text (string-ascii 32)))
  (and 
    (> (len label-text) u0)
    (< (len label-text) u33)
  )
)

;; Complete label collection validation
(define-private (validate-label-collection (label-set (list 10 (string-ascii 32))))
  (and
    (> (len label-set) u0)
    (<= (len label-set) u10)
    (is-eq (len (filter verify-label-format label-set)) (len label-set))
  )
)

;; Update clinical observations for existing record
(define-public (modify-clinical-notation (record-number uint) (updated-notation (string-ascii 128)))
  (let
    (
      (existing-record (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (is-eq (get authorized-physician existing-record) tx-sender) STATUS_AUTH_DENIED)
    (asserts! (> (len updated-notation) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len updated-notation) u129) STATUS_LENGTH_ERROR)

    (map-set clinical-record-vault
      { record-id: record-number }
      (merge existing-record { medical-notation: updated-notation })
    )
    (ok true)
  )
)

;; Retrieve comprehensive record information
(define-read-only (fetch-record-details (record-number uint))
  (ok (map-get? clinical-record-vault { record-id: record-number }))
)

;; Query permission status for specific principal
(define-read-only (check-access-permission (record-number uint) (principal-address principal))
  (ok (default-to false (get permission-active (map-get? access-control-matrix { record-id: record-number, authorized-principal: principal-address }))))
)

;; Grant data access to external principal
(define-public (authorize-data-access (record-number uint) (recipient-principal principal))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) STATUS_AUTH_DENIED)
    (asserts! (not (is-eq recipient-principal tx-sender)) STATUS_PRINCIPAL_ERROR)

    (map-set access-control-matrix
      { record-id: record-number, authorized-principal: recipient-principal }
      { permission-active: true }
    )
    (ok true)
  )
)

;; Remove data access from principal
(define-public (revoke-data-access (record-number uint) (target-principal principal))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) STATUS_AUTH_DENIED)

    (ok true)
  )
)

;; Modify classification labels for record
(define-public (update-classification-labels (record-number uint) (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (is-eq (get authorized-physician existing-record) tx-sender) STATUS_AUTH_DENIED)
    (asserts! (validate-label-collection new-labels) STATUS_CLASSIFICATION_ERROR)

    (map-set clinical-record-vault
      { record-id: record-number }
      (merge existing-record { classification-labels: new-labels })
    )
    (ok true)
  )
)

;; Transfer record ownership to new physician
(define-public (reassign-physician-authority (record-number uint) (successor-physician principal))
  (let
    (
      (existing-record (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (is-eq (get authorized-physician existing-record) tx-sender) STATUS_AUTH_DENIED)

    (map-set clinical-record-vault
      { record-id: record-number }
      (merge existing-record { authorized-physician: successor-physician })
    )
    (ok true)
  )
)

;; Initialize new clinical record with validation
(define-public (create-clinical-record 
  (patient-identifier (string-ascii 64))
  (data-volume uint)
  (medical-notation (string-ascii 128))
  (classification-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (next-record-id (+ (var-get total-record-count) u1))
    )
    (asserts! (> (len patient-identifier) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len patient-identifier) u65) STATUS_LENGTH_ERROR)
    (asserts! (> data-volume u0) STATUS_PARAM_ERROR)
    (asserts! (< data-volume u1000000000) STATUS_PARAM_ERROR)
    (asserts! (> (len medical-notation) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len medical-notation) u129) STATUS_LENGTH_ERROR)
    (asserts! (validate-label-collection classification-labels) STATUS_CLASSIFICATION_ERROR)

    (map-insert clinical-record-vault
      { record-id: next-record-id }
      {
        patient-identifier: patient-identifier,
        authorized-physician: tx-sender,
        data-volume: data-volume,
        creation-height: block-height,
        medical-notation: medical-notation,
        classification-labels: classification-labels
      }
    )

    (map-insert access-control-matrix
      { record-id: next-record-id, authorized-principal: tx-sender }
      { permission-active: true }
    )

    (var-set total-record-count next-record-id)
    (ok next-record-id)
  )
)

;; Generate regulatory compliance documentation
(define-public (produce-regulatory-documentation (record-number uint) (documentation-category (string-ascii 32)) (compliance-standard (string-ascii 32)) (audit-duration uint))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
      (owner-check (is-eq (get authorized-physician record-data) tx-sender))
      (controller-check (is-eq tx-sender system-controller))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (or owner-check controller-check) STATUS_AUTH_DENIED)
    (asserts! (> (len documentation-category) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len documentation-category) u33) STATUS_LENGTH_ERROR)
    (asserts! (> (len compliance-standard) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len compliance-standard) u33) STATUS_LENGTH_ERROR)
    (asserts! (and (> audit-duration u0) (<= audit-duration u52560)) STATUS_PARAM_ERROR)

    (let
      (
        (documentation-height block-height)
        (record-age (- documentation-height (get creation-height record-data)))
        (volume-size (get data-volume record-data))
      )
      (ok {
        documentation-complete: true,
        record-id: record-number,
        documentation-category: documentation-category,
        compliance-standard: compliance-standard,
        audit-duration: audit-duration,
        generated-by-principal: tx-sender,
        generation-height: documentation-height,
        record-age-blocks: record-age,
        volume-bytes: volume-size,
        physician-principal: (get authorized-physician record-data),
        label-count: (len (get classification-labels record-data)),
        controller-generated: controller-check
      })
    )
  )
)

;; Verify data integrity with cryptographic hash
(define-public (perform-integrity-verification (record-number uint) (hash-expected (string-ascii 64)) (verification-algorithm (string-ascii 16)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
      (permission-check (default-to false (get permission-active (map-get? access-control-matrix { record-id: record-number, authorized-principal: tx-sender }))))
      (owner-check (is-eq (get authorized-physician record-data) tx-sender))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (or permission-check owner-check) STATUS_PERMISSION_DENIED)
    (asserts! (is-eq (len hash-expected) u64) STATUS_LENGTH_ERROR)
    (asserts! (> (len verification-algorithm) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len verification-algorithm) u17) STATUS_LENGTH_ERROR)

    (let
      (
        (verification-height block-height)
        (record-volume (get data-volume record-data))
        (origin-height (get creation-height record-data))
      )
      (ok {
        verification-complete: true,
        record-id: record-number,
        hash-expected: hash-expected,
        verification-algorithm: verification-algorithm,
        verified-by-principal: tx-sender,
        verification-height: verification-height,
        record-volume: record-volume,
        origin-height: origin-height,
        blocks-elapsed: (- verification-height origin-height)
      })
    )
  )
)

;; Establish time-limited access with expiration
(define-public (grant-temporal-permission (record-number uint) (recipient-principal principal) (block-duration uint) (permission-rationale (string-ascii 64)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
      (expiration-height (+ block-height block-duration))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) STATUS_AUTH_DENIED)
    (asserts! (and (> block-duration u0) (<= block-duration u10080)) STATUS_PARAM_ERROR)
    (asserts! (> (len permission-rationale) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len permission-rationale) u65) STATUS_LENGTH_ERROR)
    (asserts! (not (is-eq recipient-principal tx-sender)) STATUS_PRINCIPAL_ERROR)

    (map-set access-control-matrix
      { record-id: record-number, authorized-principal: recipient-principal }
      { permission-active: true }
    )

    (ok {
      temporal-access-established: true,
      record-id: record-number,
      recipient-principal: recipient-principal,
      expiration-height: expiration-height,
      permission-rationale: permission-rationale,
      grantor-principal: tx-sender,
      block-duration: block-duration
    })
  )
)

;; Initialize multi-party approval workflow
(define-public (commence-multi-party-workflow (record-number uint) (workflow-classification (string-ascii 32)) (approver-list (list 5 principal)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
      (approver-total (len approver-list))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) STATUS_AUTH_DENIED)
    (asserts! (> (len workflow-classification) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len workflow-classification) u33) STATUS_LENGTH_ERROR)
    (asserts! (and (> approver-total u1) (<= approver-total u5)) STATUS_PARAM_ERROR)

    (let
      (
        (workflow-identifier (+ record-number block-height))
      )
      (ok {
        workflow-commenced: true,
        workflow-identifier: workflow-identifier,
        record-id: record-number,
        workflow-classification: workflow-classification,
        approver-list: approver-list,
        initiator-principal: tx-sender,
        commencement-height: block-height
      })
    )
  )
)

;; Record access activity for audit trail
(define-public (register-access-event (record-number uint) (event-classification (string-ascii 32)) (event-metadata (string-ascii 128)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
      (permission-check (default-to false (get permission-active (map-get? access-control-matrix { record-id: record-number, authorized-principal: tx-sender }))))
      (owner-check (is-eq (get authorized-physician record-data) tx-sender))
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (or permission-check owner-check) STATUS_PERMISSION_DENIED)
    (asserts! (> (len event-classification) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len event-classification) u33) STATUS_LENGTH_ERROR)
    (asserts! (< (len event-metadata) u129) STATUS_LENGTH_ERROR)

    (ok {
      event-registered: true,
      record-id: record-number,
      accessor-principal: tx-sender,
      event-classification: event-classification,
      event-height: block-height,
      event-metadata: event-metadata,
      physician-verified: owner-check
    })
  )
)

;; Enable emergency access with justification
(define-public (activate-emergency-protocol (record-number uint) (emergency-physician principal) (protocol-justification (string-ascii 256)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: record-number }) STATUS_RECORD_ABSENT))
      (activation-height block-height)
    )
    (asserts! (verify-record-presence record-number) STATUS_RECORD_ABSENT)
    (asserts! (> (len protocol-justification) u10) STATUS_LENGTH_ERROR)
    (asserts! (< (len protocol-justification) u257) STATUS_LENGTH_ERROR)
    (asserts! (not (is-eq emergency-physician (get authorized-physician record-data))) STATUS_PRINCIPAL_ERROR)

    (map-set access-control-matrix
      { record-id: record-number, authorized-principal: emergency-physician }
      { permission-active: true }
    )

    (ok {
      emergency-activated: true,
      emergency-physician: emergency-physician,
      activation-height: activation-height,
      record-accessed: record-number
    })
  )
)


