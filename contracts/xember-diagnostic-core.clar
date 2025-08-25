;; xember-diagnostic-core
;; =========================================================
;; ADMINISTRATIVE CONFIGURATION AND ERROR HANDLING
;; =========================================================

;; System administrator designation
(define-constant vault-controller tx-sender)

;; Comprehensive error response definitions
(define-constant ERR_RECORD_NOT_FOUND (err u401))
(define-constant ERR_DUPLICATE_ENTRY (err u402)) 
(define-constant ERR_SIZE_LIMIT_EXCEEDED (err u403))
(define-constant ERR_INVALID_FORMAT (err u407))
(define-constant ERR_INVALID_CLASSIFICATION (err u408))
(define-constant ERR_PERMISSION_DENIED (err u409))
(define-constant ERR_UNAUTHORIZED_ACCESS (err u404))
(define-constant ERR_UNKNOWN_PRACTITIONER (err u405))
(define-constant ERR_ADMIN_ONLY (err u406))


;; =========================================================
;; SYSTEM STATE MANAGEMENT
;; =========================================================

;; Global record tracking counter
(define-data-var total-vault-entries uint u0)

;; =========================================================
;; CORE DATA STRUCTURES
;; =========================================================

;; Medical record storage architecture
(define-map medical-vault-entries
  { record-id: uint }
  {
    patient-code: (string-ascii 64),
    attending-physician: principal,
    data-size: uint,
    creation-block: uint,
    medical-notes: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access permission management system
(define-map vault-access-permissions
  { record-id: uint, accessor-principal: principal }
  { has-access: bool }
)

;; =========================================================
;; PRIVATE VALIDATION FUNCTIONS
;; =========================================================

;; Tag format validation helper
(define-private (is-valid-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Classification collection validator
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter is-valid-tag tag-list)) (len tag-list))
  )
)

;; Record existence checker
(define-private (vault-entry-exists? (record-id uint))
  (is-some (map-get? medical-vault-entries { record-id: record-id }))
)

;; Physician ownership verification
(define-private (verify-physician-ownership? (record-id uint) (physician-address principal))
  (match (map-get? medical-vault-entries { record-id: record-id })
    entry-data (is-eq (get attending-physician entry-data) physician-address)
    false
  )
)

;; Data size retrieval utility
(define-private (get-entry-data-size (record-id uint))
  (default-to u0
    (get data-size
      (map-get? medical-vault-entries { record-id: record-id })
    )
  )
)

;; =========================================================
;; PUBLIC INTERFACE FUNCTIONS
;; =========================================================

;; Medical record creation and registration
(define-public (create-medical-entry 
  (patient-code (string-ascii 64))
  (data-size uint)
  (medical-notes (string-ascii 128))
  (classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-record-id (+ (var-get total-vault-entries) u1))
    )
    ;; Comprehensive input validation
    (asserts! (> (len patient-code) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len patient-code) u65) ERR_INVALID_FORMAT)
    (asserts! (> data-size u0) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (< data-size u1000000000) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (> (len medical-notes) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len medical-notes) u129) ERR_INVALID_FORMAT)
    (asserts! (validate-tag-collection classification-tags) ERR_INVALID_CLASSIFICATION)

    ;; Store medical record in vault
    (map-insert medical-vault-entries
      { record-id: new-record-id }
      {
        patient-code: patient-code,
        attending-physician: tx-sender,
        data-size: data-size,
        creation-block: block-height,
        medical-notes: medical-notes,
        classification-tags: classification-tags
      }
    )

    ;; Grant initial access to creating physician
    (map-insert vault-access-permissions
      { record-id: new-record-id, accessor-principal: tx-sender }
      { has-access: true }
    )

    ;; Update global counter
    (var-set total-vault-entries new-record-id)
    (ok new-record-id)
  )
)

;; Transfer record ownership to new physician
(define-public (transfer-record-ownership (record-id uint) (new-physician principal))
  (let
    (
      (current-entry (unwrap! (map-get? medical-vault-entries { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Validate record existence and ownership
    (asserts! (vault-entry-exists? record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get attending-physician current-entry) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    ;; Update physician assignment
    (map-set medical-vault-entries
      { record-id: record-id }
      (merge current-entry { attending-physician: new-physician })
    )
    (ok true)
  )
)

;; Retrieve medical record classifications
(define-public (get-record-classifications (record-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-vault-entries { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get classification-tags vault-entry))
  )
)

;; Query attending physician information
(define-public (get-attending-physician (record-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-vault-entries { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get attending-physician vault-entry))
  )
)

;; Retrieve record creation timestamp
(define-public (get-creation-timestamp (record-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-vault-entries { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get creation-block vault-entry))
  )
)

;; Get total number of vault entries
(define-public (get-total-entries)
  (ok (var-get total-vault-entries))
)

;; Query record data size
(define-public (get-record-data-size (record-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-vault-entries { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get data-size vault-entry))
  )
)

;; Retrieve medical notes from record
(define-public (get-medical-notes (record-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-vault-entries { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get medical-notes vault-entry))
  )
)

;; Check access permissions for specific user
(define-public (check-access-permission (record-id uint) (accessor-principal principal))
  (let
    (
      (permission-entry (unwrap! (map-get? vault-access-permissions { record-id: record-id, accessor-principal: accessor-principal }) ERR_PERMISSION_DENIED))
    )
    (ok (get has-access permission-entry))
  )
)

;; Comprehensive record metadata update
(define-public (update-record-metadata 
  (record-id uint)
  (updated-patient-code (string-ascii 64))
  (updated-data-size uint)
  (updated-medical-notes (string-ascii 128))
  (updated-classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (existing-entry (unwrap! (map-get? medical-vault-entries { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Validate record existence and authorization
    (asserts! (vault-entry-exists? record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get attending-physician existing-entry) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    ;; Validate updated inputs
    (asserts! (> (len updated-patient-code) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len updated-patient-code) u65) ERR_INVALID_FORMAT)
    (asserts! (> updated-data-size u0) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (< updated-data-size u1000000000) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (> (len updated-medical-notes) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len updated-medical-notes) u129) ERR_INVALID_FORMAT)
    (asserts! (validate-tag-collection updated-classification-tags) ERR_INVALID_CLASSIFICATION)

    ;; Apply metadata updates
    (map-set medical-vault-entries
      { record-id: record-id }
      (merge existing-entry { 
        patient-code: updated-patient-code, 
        data-size: updated-data-size, 
        medical-notes: updated-medical-notes, 
        classification-tags: updated-classification-tags 
      })
    )
    (ok true)
  )
)

