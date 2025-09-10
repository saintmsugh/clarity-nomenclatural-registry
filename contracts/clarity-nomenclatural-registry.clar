;; Nomenclatural-Reference-Hub
;; Enables secure tracking of plant material through decentralized verification mechanisms
;; Implements granular access management for research collaboration workflows

;; ===============================
;; DATA STORAGE ARCHITECTURE
;; ===============================

;; Scientific specimen repository with comprehensive metadata tracking
(define-map botanical-specimen-registry
  { specimen-id: uint }
  {
    scientific-name: (string-ascii 80),
    material-guardian: principal,
    measurement-data: uint,
    registration-block: uint,
    research-notes: (string-ascii 256),
    molecular-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research access control matrix for collaborative studies
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { access-granted: bool }
)

;; ===============================
;; PROTOCOL CONFIGURATION
;; ===============================

;; System error definitions for validation failures
(define-constant ERR_ACCESS_DENIED (err u700))
(define-constant ERR_SPECIMEN_NOT_FOUND (err u701))
(define-constant ERR_DUPLICATE_REGISTRATION (err u702))
(define-constant ERR_INVALID_NAME_FORMAT (err u703))
(define-constant ERR_MEASUREMENT_OUT_OF_RANGE (err u704))
(define-constant ERR_PERMISSION_VIOLATION (err u705))

;; Protocol administrator identification
(define-constant CONTRACT_OWNER tx-sender)

;; Sequential identifier tracking for new specimens
(define-data-var specimen-counter uint u0)

;; ===============================
;; INTERNAL VALIDATION LOGIC
;; ===============================

;; Confirms existence of specimen record in registry
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-specimen-registry { specimen-id: specimen-id }))
)

;; Validates molecular identifier format according to scientific standards
(define-private (validate-molecular-markers (identifiers (list 8 (string-ascii 40))))
  (and
    (> (len identifiers) u0)
    (<= (len identifiers) u8)
    (is-eq (len (filter validate-single-marker identifiers)) (len identifiers))
  )
)

;; Verifies caller identity matches specimen guardian
(define-private (confirm-guardian-authority (specimen-id uint) (caller principal))
  (match (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    specimen-data (is-eq (get material-guardian specimen-data) caller)
    false
  )
)

;; Retrieves measurement value from specimen record
(define-private (get-specimen-measurement (specimen-id uint))
  (default-to u0 
    (get measurement-data 
      (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    )
  )
)

;; Validates individual molecular marker format compliance
(define-private (validate-single-marker (identifier (string-ascii 40)))
  (and 
    (> (len identifier) u0)
    (< (len identifier) u41)
  )
)

;; ===============================
;; PUBLIC QUERY FUNCTIONS
;; ===============================

;; Generates formatted display of specimen information for user interfaces
(define-public (display-specimen-details (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return formatted specimen data for display systems
    (ok {
      display-type: "Botanical Specimen Details",
      scientific-name: (get scientific-name specimen-data),
      material-guardian: (get material-guardian specimen-data),
      research-notes: (get research-notes specimen-data),
      molecular-identifiers: (get molecular-identifiers specimen-data)
    })
  )
)

;; Retrieves core specimen information with minimal blockchain overhead
(define-public (get-specimen-summary (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return essential specimen information for quick reference
    (ok {
      scientific-name: (get scientific-name specimen-data),
      material-guardian: (get material-guardian specimen-data),
      measurement-data: (get measurement-data specimen-data)
    })
  )
)

;; ===============================
;; SPECIMEN MANAGEMENT FUNCTIONS
;; ===============================

;; Registers new botanical specimen with complete scientific documentation
(define-public (register-botanical-material (name (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (identifiers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Validate scientific name format and length requirements
    (asserts! (> (len name) u0) ERR_INVALID_NAME_FORMAT)
    (asserts! (< (len name) u81) ERR_INVALID_NAME_FORMAT)
    ;; Validate measurement data within acceptable scientific ranges
    (asserts! (> measurements u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< measurements u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Validate research notes format and content length
    (asserts! (> (len notes) u0) ERR_INVALID_NAME_FORMAT)
    (asserts! (< (len notes) u257) ERR_INVALID_NAME_FORMAT)
    ;; Validate molecular identifier format compliance
    (asserts! (validate-molecular-markers identifiers) ERR_INVALID_NAME_FORMAT)

    ;; Create permanent specimen record in distributed registry
    (map-insert botanical-specimen-registry
      { specimen-id: specimen-id }
      {
        scientific-name: name,
        material-guardian: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        research-notes: notes,
        molecular-identifiers: identifiers
      }
    )

    ;; Initialize access permissions for specimen guardian
    (map-insert research-access-permissions
      { specimen-id: specimen-id, researcher: tx-sender }
      { access-granted: true }
    )

    ;; Update specimen counter for next registration
    (var-set specimen-counter specimen-id)
    (ok specimen-id)
  )
)

;; Alternative registration function with restructured validation sequence
(define-public (catalog-plant-specimen (name (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (identifiers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific nomenclature validation sequence
    (asserts! (> (len name) u0) ERR_INVALID_NAME_FORMAT)
    (asserts! (< (len name) u81) ERR_INVALID_NAME_FORMAT)
    ;; Morphometric data validation sequence
    (asserts! (> measurements u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< measurements u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Research annotation validation sequence
    (asserts! (> (len notes) u0) ERR_INVALID_NAME_FORMAT)
    (asserts! (< (len notes) u257) ERR_INVALID_NAME_FORMAT)
    ;; Molecular marker validation sequence
    (asserts! (validate-molecular-markers identifiers) ERR_INVALID_NAME_FORMAT)

    ;; Commit specimen data to blockchain registry
    (map-insert botanical-specimen-registry
      { specimen-id: specimen-id }
      {
        scientific-name: name,
        material-guardian: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        research-notes: notes,
        molecular-identifiers: identifiers
      }
    )

    ;; Establish initial researcher permissions
    (map-insert research-access-permissions
      { specimen-id: specimen-id, researcher: tx-sender }
      { access-granted: true }
    )

    ;; Increment specimen registration counter
    (var-set specimen-counter specimen-id)
    (ok specimen-id)
  )
)

;; Modifies existing specimen record with updated scientific information
(define-public (update-specimen-record (specimen-id uint) (updated-name (string-ascii 80)) (updated-measurements uint) (updated-notes (string-ascii 256)) (updated-identifiers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and caller has modification privileges
    (asserts! (specimen-record-exists specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get material-guardian specimen-data) tx-sender) ERR_PERMISSION_VIOLATION)

    ;; Validate updated scientific name format
    (asserts! (> (len updated-name) u0) ERR_INVALID_NAME_FORMAT)
    (asserts! (< (len updated-name) u81) ERR_INVALID_NAME_FORMAT)
    ;; Validate updated measurement data ranges
    (asserts! (> updated-measurements u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< updated-measurements u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Validate updated research notes format
    (asserts! (> (len updated-notes) u0) ERR_INVALID_NAME_FORMAT)
    (asserts! (< (len updated-notes) u257) ERR_INVALID_NAME_FORMAT)
    ;; Validate updated molecular identifiers
    (asserts! (validate-molecular-markers updated-identifiers) ERR_INVALID_NAME_FORMAT)

    ;; Apply updates to specimen record in registry
    (map-set botanical-specimen-registry
      { specimen-id: specimen-id }
      (merge specimen-data { 
        scientific-name: updated-name, 
        measurement-data: updated-measurements, 
        research-notes: updated-notes, 
        molecular-identifiers: updated-identifiers 
      })
    )
    (ok true)
  )
)

;; Removes specimen record from botanical registry permanently
(define-public (remove-specimen-record (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and caller has removal authority
    (asserts! (specimen-record-exists specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get material-guardian specimen-data) tx-sender) ERR_PERMISSION_VIOLATION)

    ;; Execute permanent removal from botanical registry
    (map-delete botanical-specimen-registry { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; SPECIALIZED QUERY UTILITIES
;; ===============================

;; Constructs comprehensive specimen visualization package for research interfaces
(define-public (create-specimen-visualization (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Assemble complete visualization data structure
    (ok {
      name: (get scientific-name specimen-data),
      guardian: (get material-guardian specimen-data),
      measurements: (get measurement-data specimen-data),
      notes: (get research-notes specimen-data),
      identifiers: (get molecular-identifiers specimen-data)
    })
  )
)

;; Provides minimal specimen identification for citation and reference purposes
(define-public (get-specimen-citation (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return citation-ready minimal identification data
    (ok {
      scientific-name: (get scientific-name specimen-data),
      material-guardian: (get material-guardian specimen-data)
    })
  )
)

;; Extracts research notes field from specimen record for academic reference
(define-public (retrieve-research-notes (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (ok (get research-notes specimen-data))
  )
)

;; Validates registration parameters before specimen cataloging process
(define-public (verify-registration-parameters (name (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (identifiers (list 8 (string-ascii 40))))
  (begin
    ;; Verify scientific nomenclature compliance with international standards
    (asserts! (> (len name) u0) ERR_INVALID_NAME_FORMAT)
    (asserts! (< (len name) u81) ERR_INVALID_NAME_FORMAT)
    ;; Verify measurement data falls within valid scientific ranges
    (asserts! (> measurements u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< measurements u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Verify research notes meet documentation standards
    (asserts! (> (len notes) u0) ERR_INVALID_NAME_FORMAT)
    (asserts! (< (len notes) u257) ERR_INVALID_NAME_FORMAT)
    ;; Verify molecular identifiers conform to laboratory protocols
    (asserts! (validate-molecular-markers identifiers) ERR_INVALID_NAME_FORMAT)
    (ok true)
  )
)

