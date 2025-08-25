;; oracle-wellness-chainfuls
;; Advanced healthcare data management and authorization system

;; Administrative control designation
(define-constant registry-overseer tx-sender)

;; Operational failure response codes
(define-constant ERR_UNAUTHORIZED_ACCESS (err u300))
(define-constant ERR_RECORD_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_ENTRY (err u302))
(define-constant ERR_INVALID_FORMAT (err u303))
(define-constant ERR_SIZE_LIMIT_EXCEEDED (err u304))
(define-constant ERR_AUTHENTICATION_FAILED (err u305))
(define-constant ERR_UNKNOWN_PRACTITIONER (err u306))
(define-constant ERR_CLASSIFICATION_ERROR (err u307))
(define-constant ERR_PERMISSION_DENIED (err u308))

;; Global registry tracking variable
(define-data-var total-entries uint u0)

;; Core medical record storage mapping
(define-map care-records
  { entry-id: uint }
  {
    patient-code: (string-ascii 64),
    practitioner-principal: principal,
    data-size: uint,
    creation-block: uint,
    medical-notes: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for record permissions
(define-map access-permissions
  { entry-id: uint, accessor-principal: principal }
  { permission-granted: bool }
)

;; Internal tag format validation function
(define-private (check-tag-validity (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive tag collection validation function
(define-private (verify-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter check-tag-validity tag-list)) (len tag-list))
  )
)

;; Entry existence verification function
(define-private (entry-exists? (entry-id uint))
  (is-some (map-get? care-records { entry-id: entry-id }))
)

;; Practitioner ownership verification function
(define-private (confirm-ownership? (entry-id uint) (practitioner-principal principal))
  (match (map-get? care-records { entry-id: entry-id })
    record-data (is-eq (get practitioner-principal record-data) practitioner-principal)
    false
  )
)

;; Data size retrieval utility function
(define-private (get-entry-size (entry-id uint))
  (default-to u0
    (get data-size
      (map-get? care-records { entry-id: entry-id })
    )
  )
)

;; Primary record creation function with comprehensive validation
(define-public (create-care-record 
  (patient-code (string-ascii 64))
  (data-size uint)
  (medical-notes (string-ascii 128))
  (classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (entry-id (+ (var-get total-entries) u1))
    )
    (asserts! (> (len patient-code) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len patient-code) u65) ERR_INVALID_FORMAT)
    (asserts! (> data-size u0) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (< data-size u1000000000) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (> (len medical-notes) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len medical-notes) u129) ERR_INVALID_FORMAT)
    (asserts! (verify-tag-collection classification-tags) ERR_CLASSIFICATION_ERROR)

    (map-insert care-records
      { entry-id: entry-id }
      {
        patient-code: patient-code,
        practitioner-principal: tx-sender,
        data-size: data-size,
        creation-block: block-height,
        medical-notes: medical-notes,
        classification-tags: classification-tags
      }
    )

    (map-insert access-permissions
      { entry-id: entry-id, accessor-principal: tx-sender }
      { permission-granted: true }
    )

    (var-set total-entries entry-id)
    (ok entry-id)
  )
)

;; Practitioner reassignment function for existing records
(define-public (transfer-record-ownership (entry-id uint) (new-practitioner-principal principal))
  (let
    (
      (record-data (unwrap! (map-get? care-records { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (entry-exists? entry-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get practitioner-principal record-data) tx-sender) ERR_AUTHENTICATION_FAILED)

    (map-set care-records
      { entry-id: entry-id }
      (merge record-data { practitioner-principal: new-practitioner-principal })
    )
    (ok true)
  )
)

;; Classification tag retrieval function
(define-public (fetch-record-tags (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? care-records { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get classification-tags record-data))
  )
)

;; Practitioner information query function
(define-public (get-record-practitioner (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? care-records { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get practitioner-principal record-data))
  )
)

;; Creation timestamp query function
(define-public (get-record-timestamp (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? care-records { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get creation-block record-data))
  )
)

;; Total registry count query function
(define-public (get-total-record-count)
  (ok (var-get total-entries))
)

;; Record size information query function
(define-public (get-record-size (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? care-records { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get data-size record-data))
  )
)

;; Medical notes retrieval function
(define-public (get-medical-summary (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? care-records { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get medical-notes record-data))
  )
)

;; Access permission verification function
(define-public (check-access-rights (entry-id uint) (accessor-principal principal))
  (let
    (
      (permission-data (unwrap! (map-get? access-permissions { entry-id: entry-id, accessor-principal: accessor-principal }) ERR_PERMISSION_DENIED))
    )
    (ok (get permission-granted permission-data))
  )
)

;; Comprehensive record metadata update function
(define-public (modify-record-data 
  (entry-id uint)
  (new-patient-code (string-ascii 64))
  (new-data-size uint)
  (new-medical-notes (string-ascii 128))
  (new-classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (record-data (unwrap! (map-get? care-records { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (entry-exists? entry-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get practitioner-principal record-data) tx-sender) ERR_AUTHENTICATION_FAILED)
    (asserts! (> (len new-patient-code) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len new-patient-code) u65) ERR_INVALID_FORMAT)
    (asserts! (> new-data-size u0) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (< new-data-size u1000000000) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (> (len new-medical-notes) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len new-medical-notes) u129) ERR_INVALID_FORMAT)
    (asserts! (verify-tag-collection new-classification-tags) ERR_CLASSIFICATION_ERROR)

    (map-set care-records
      { entry-id: entry-id }
      (merge record-data { 
        patient-code: new-patient-code, 
        data-size: new-data-size, 
        medical-notes: new-medical-notes, 
        classification-tags: new-classification-tags 
      })
    )
    (ok true)
  )
)

