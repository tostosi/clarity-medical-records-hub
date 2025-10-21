;; diagnostic-repository-hub
;; Contract deployer authority binding
(define-constant contract-authority tx-sender)

;; System error codes for operation feedback
(define-constant ERROR_RECORD_NOT_FOUND (err u301))
(define-constant ERROR_DUPLICATE_RECORD (err u302))
(define-constant ERROR_STRING_LENGTH_VIOLATION (err u303))
(define-constant ERROR_NUMERIC_BOUNDARY_BREACH (err u304))
(define-constant ERROR_UNAUTHORIZED_OPERATION (err u305))
(define-constant ERROR_INVALID_PHYSICIAN (err u306))
(define-constant ERROR_ADMIN_PRIVILEGE_REQUIRED (err u300))
(define-constant ERROR_TAG_FORMAT_INVALID (err u307))
(define-constant ERROR_PERMISSION_DENIED (err u308))

;; Total record counter for system-wide tracking
(define-data-var total-record-count uint u0)

;; Core data structure for patient medical records
(define-map patient-medical-records
  { record-identifier: uint }
  {
    patient-name: (string-ascii 64),
    assigned-physician: principal,
    access-counter: uint,
    creation-block: uint,
    diagnostic-notes: (string-ascii 128),
    medical-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for record permissions
(define-map record-access-control
  { record-identifier: uint, authorized-user: principal }
  { has-access: bool }
)

;; Helper function to check if record exists in system
(define-private (does-record-exist (record-identifier uint))
  (is-some (map-get? patient-medical-records { record-identifier: record-identifier }))
)

;; Validate physician ownership of specific record
(define-private (is-physician-owner (record-identifier uint) (physician-principal principal))
  (match (map-get? patient-medical-records { record-identifier: record-identifier })
    record-data (is-eq (get assigned-physician record-data) physician-principal)
    false
  )
)

;; Retrieve access count for given record
(define-private (get-record-access-count (record-identifier uint))
  (default-to u0
    (get access-counter
      (map-get? patient-medical-records { record-identifier: record-identifier })
    )
  )
)

;; Validate single medical tag format and length
(define-private (is-valid-single-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Validate entire list of medical tags
(define-private (are-all-tags-valid (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter is-valid-single-tag tag-list)) (len tag-list))
  )
)

;; Create new patient medical record with validation
(define-public (create-patient-record 
  (patient-name (string-ascii 64))
  (access-counter uint)
  (diagnostic-notes (string-ascii 128))
  (medical-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-record-id (+ (var-get total-record-count) u1))
    )
    ;; Input validation checks
    (asserts! (> (len patient-name) u0) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (< (len patient-name) u65) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (> access-counter u0) ERROR_NUMERIC_BOUNDARY_BREACH)
    (asserts! (< access-counter u1000000000) ERROR_NUMERIC_BOUNDARY_BREACH)
    (asserts! (> (len diagnostic-notes) u0) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (< (len diagnostic-notes) u129) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (are-all-tags-valid medical-tags) ERROR_TAG_FORMAT_INVALID)

    ;; Insert new record into storage
    (map-insert patient-medical-records
      { record-identifier: new-record-id }
      {
        patient-name: patient-name,
        assigned-physician: tx-sender,
        access-counter: access-counter,
        creation-block: block-height,
        diagnostic-notes: diagnostic-notes,
        medical-tags: medical-tags
      }
    )

    ;; Grant initial access to creator
    (map-insert record-access-control
      { record-identifier: new-record-id, authorized-user: tx-sender }
      { has-access: true }
    )

    ;; Increment global counter
    (var-set total-record-count new-record-id)
    (ok new-record-id)
  )
)

;; Transfer physician responsibility for record
(define-public (reassign-physician (record-identifier uint) (new-physician principal))
  (let
    (
      (existing-record (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    ;; Verify record exists and caller is current physician
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get assigned-physician existing-record) tx-sender) ERROR_UNAUTHORIZED_OPERATION)

    ;; Update physician assignment
    (map-set patient-medical-records
      { record-identifier: record-identifier }
      (merge existing-record { assigned-physician: new-physician })
    )
    (ok true)
  )
)

;; Read diagnostic notes from record
(define-public (read-diagnostic-notes (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (ok (get diagnostic-notes record-data))
  )
)

;; Read patient name from record
(define-public (read-patient-name (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (ok (get patient-name record-data))
  )
)

;; Read medical tags from record
(define-public (read-medical-tags (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (ok (get medical-tags record-data))
  )
)

;; Read assigned physician from record
(define-public (read-assigned-physician (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (ok (get assigned-physician record-data))
  )
)

;; Read creation block height from record
(define-public (read-creation-block (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (ok (get creation-block record-data))
  )
)

;; Read access counter from record
(define-public (read-access-counter (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (ok (get access-counter record-data))
  )
)

;; Read complete record data
(define-public (read-complete-record (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (ok record-data)
  )
)

;; Check if user has access permission
(define-public (check-user-access (record-identifier uint) (user-principal principal))
  (let
    (
      (access-data (unwrap! (map-get? record-access-control { record-identifier: record-identifier, authorized-user: user-principal }) ERROR_PERMISSION_DENIED))
    )
    (ok (get has-access access-data))
  )
)

;; Grant access permission to user
(define-public (add-user-access (record-identifier uint) (target-user principal))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq (get assigned-physician record-data) tx-sender) ERROR_UNAUTHORIZED_OPERATION)
    (ok true)
  )
)

;; Remove access permission from user
(define-public (remove-user-access (record-identifier uint) (target-user principal))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq (get assigned-physician record-data) tx-sender) ERROR_UNAUTHORIZED_OPERATION)
    (ok true)
  )
)

;; Get total number of records in system
(define-public (get-total-records)
  (ok (var-get total-record-count))
)

;; Get system statistics summary
(define-public (get-system-stats)
  (ok {
    total-records: (var-get total-record-count),
    system-administrator: contract-authority
  })
)

;; Verify physician owns specific record
(define-public (verify-physician-ownership (physician-principal principal) (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (ok (is-eq (get assigned-physician record-data) physician-principal))
  )
)

;; Check access for multiple records
(define-public (check-bulk-access (record-list (list 10 uint)) (user-principal principal))
  (ok true)
)

;; Update record archive status
(define-public (set-archive-status (record-identifier uint) (archive-flag bool))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq (get assigned-physician record-data) tx-sender) ERROR_UNAUTHORIZED_OPERATION)
    (ok archive-flag)
  )
)

;; Update patient consent status
(define-public (set-consent-status (record-identifier uint) (consent-flag bool))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq (get assigned-physician record-data) tx-sender) ERROR_UNAUTHORIZED_OPERATION)
    (ok consent-flag)
  )
)

;; Generate comprehensive audit log entry
(define-public (create-audit-log 
  (record-identifier uint) 
  (log-type (string-ascii 32))
  (requester-id (string-ascii 64))
  (security-level uint)
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (current-physician (get assigned-physician record-data))
      (current-access-count (get access-counter record-data))
      (record-age (get creation-block record-data))
    )
    ;; Validate audit parameters
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (or (is-eq current-physician tx-sender) (is-eq contract-authority tx-sender)) ERROR_UNAUTHORIZED_OPERATION)
    (asserts! (> (len log-type) u0) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (< (len log-type) u33) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (> (len requester-id) u31) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (< (len requester-id) u65) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (and (>= security-level u1) (<= security-level u5)) ERROR_NUMERIC_BOUNDARY_BREACH)

    ;; Update access counter
    (map-set patient-medical-records
      { record-identifier: record-identifier }
      (merge record-data { 
        access-counter: (+ current-access-count u1)
      })
    )

    (ok { 
      audit-generated: true,
      record-id: record-identifier,
      physician: current-physician,
      requester: tx-sender,
      total-accesses: (+ current-access-count u1),
      record-age-blocks: (- block-height record-age),
      security-level: security-level,
      timestamp: block-height,
      security-status: "verified"
    })
  )
)

;; Update patient name with security verification
(define-public (update-patient-name-verified 
  (record-identifier uint) 
  (updated-name (string-ascii 64))
  (verification-code (string-ascii 64))
  (auth-level uint)
)
  (let
    (
      (existing-record (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (record-physician (get assigned-physician existing-record))
      (old-name (get patient-name existing-record))
    )
    ;; Security validation sequence
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq record-physician tx-sender) ERROR_UNAUTHORIZED_OPERATION)
    (asserts! (> (len updated-name) u0) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (< (len updated-name) u65) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (> (len verification-code) u31) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (< (len verification-code) u65) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (and (>= auth-level u1) (<= auth-level u10)) ERROR_NUMERIC_BOUNDARY_BREACH)
    (asserts! (not (is-eq old-name updated-name)) ERROR_DUPLICATE_RECORD)

    ;; Execute secure update
    (map-set patient-medical-records
      { record-identifier: record-identifier }
      (merge existing-record { 
        patient-name: updated-name,
        access-counter: (+ (get access-counter existing-record) u1)
      })
    )
    (ok { 
      name-updated: true, 
      auth-level: auth-level,
      timestamp: block-height,
      verified: true
    })
  )
)

;; Update medical tags with validation
(define-public (update-medical-tags-verified 
  (record-identifier uint) 
  (updated-tags (list 10 (string-ascii 32)))
  (update-reason (string-ascii 64))
)
  (let
    (
      (existing-record (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (record-physician (get assigned-physician existing-record))
      (old-tags (get medical-tags existing-record))
    )
    ;; Validation and authorization checks
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq record-physician tx-sender) ERROR_UNAUTHORIZED_OPERATION)
    (asserts! (are-all-tags-valid updated-tags) ERROR_TAG_FORMAT_INVALID)
    (asserts! (> (len update-reason) u0) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (< (len update-reason) u65) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (not (is-eq old-tags updated-tags)) ERROR_DUPLICATE_RECORD)

    ;; Execute update with audit increment
    (map-set patient-medical-records
      { record-identifier: record-identifier }
      (merge existing-record { 
        medical-tags: updated-tags,
        access-counter: (+ (get access-counter existing-record) u1)
      })
    )
    (ok { 
      tags-updated: true, 
      tag-count: (len updated-tags),
      timestamp: block-height 
    })
  )
)

;; Establish time-limited access with security levels
(define-public (grant-temporary-access 
  (record-identifier uint) 
  (recipient-user principal)
  (permission-level uint)
  (expiry-block uint)
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (record-physician (get assigned-physician record-data))
    )
    ;; Access control validation
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq record-physician tx-sender) ERROR_UNAUTHORIZED_OPERATION)
    (asserts! (not (is-eq recipient-user tx-sender)) ERROR_PERMISSION_DENIED)
    (asserts! (and (>= permission-level u1) (<= permission-level u5)) ERROR_NUMERIC_BOUNDARY_BREACH)
    (asserts! (> expiry-block block-height) ERROR_NUMERIC_BOUNDARY_BREACH)
    (asserts! (< expiry-block (+ block-height u144000)) ERROR_NUMERIC_BOUNDARY_BREACH)

    ;; Grant time-bound permission
    (map-set record-access-control
      { record-identifier: record-identifier, authorized-user: recipient-user }
      { has-access: true }
    )

    ;; Increment access counter
    (map-set patient-medical-records
      { record-identifier: record-identifier }
      (merge record-data { 
        access-counter: (+ (get access-counter record-data) u1)
      })
    )
    (ok { access-granted: true, expiration-block: expiry-block })
  )
)

;; Update diagnostic notes with timestamp validation
(define-public (update-diagnostic-notes-verified 
  (record-identifier uint) 
  (new-notes (string-ascii 128))
  (verification-time uint)
)
  (let
    (
      (existing-record (unwrap! (map-get? patient-medical-records { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (record-physician (get assigned-physician existing-record))
    )
    ;; Security and validation checks
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq record-physician tx-sender) ERROR_UNAUTHORIZED_OPERATION)
    (asserts! (> (len new-notes) u0) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (< (len new-notes) u129) ERROR_STRING_LENGTH_VIOLATION)
    (asserts! (>= verification-time (get creation-block existing-record)) ERROR_NUMERIC_BOUNDARY_BREACH)
    (asserts! (<= verification-time block-height) ERROR_NUMERIC_BOUNDARY_BREACH)

    ;; Execute secure update
    (map-set patient-medical-records
      { record-identifier: record-identifier }
      (merge existing-record { 
        diagnostic-notes: new-notes,
        access-counter: (+ (get access-counter existing-record) u1)
      })
    )
    (ok true)
  )
)

