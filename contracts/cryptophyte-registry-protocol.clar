;; Cryptophyte Registry Protocol
;; Decentralized specimen authentication framework utilizing distributed ledger technology
;; Enables secure botanical data management with comprehensive access control mechanisms
;; Supports collaborative research initiatives through permissioned data sharing protocols

;; ===============================
;; STORAGE LAYER DEFINITIONS
;; ===============================

;; Central specimen data repository with complete taxonomic metadata
(define-map specimen-database
  { specimen-id: uint }
  {
    scientific-designation: (string-ascii 80),
    specimen-guardian: principal,
    measurement-data: uint,
    registration-block: uint,
    research-notes: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research collaboration authorization matrix for specimen access control
(define-map researcher-permissions
  { specimen-id: uint, researcher-address: principal }
  { access-granted: bool }
)

;; ===============================
;; PROTOCOL CONSTANTS AND VARIABLES
;; ===============================

;; System administrator and error code definitions
(define-constant CONTRACT_ADMINISTRATOR tx-sender)
(define-constant ERROR_ACCESS_DENIED (err u700))
(define-constant ERROR_INVALID_MEASUREMENT (err u704))
(define-constant ERROR_INSUFFICIENT_PRIVILEGES (err u705))
(define-constant ERROR_SPECIMEN_NOT_FOUND (err u701))
(define-constant ERROR_DUPLICATE_REGISTRATION (err u702))
(define-constant ERROR_INVALID_NOMENCLATURE (err u703))

;; Global specimen counter for unique identifier generation
(define-data-var specimen-counter uint u0)

;; ===============================
;; PRIVATE UTILITY FUNCTIONS
;; ===============================

;; Verifies existence of specimen record in database
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? specimen-database { specimen-id: specimen-id }))
)

;; Validates genetic marker array against protocol standards
(define-private (validate-genetic-markers (markers (list 8 (string-ascii 40))))
  (and
    (> (len markers) u0)
    (<= (len markers) u8)
    (is-eq (len (filter validate-single-marker markers)) (len markers))
  )
)

;; Confirms user authorization as specimen custodian
(define-private (confirm-specimen-ownership (specimen-id uint) (guardian principal))
  (match (map-get? specimen-database { specimen-id: specimen-id })
    specimen-data (is-eq (get specimen-guardian specimen-data) guardian)
    false
  )
)

;; Extracts morphological measurement from specimen record
(define-private (retrieve-measurement-value (specimen-id uint))
  (default-to u0 
    (get measurement-data 
      (map-get? specimen-database { specimen-id: specimen-id })
    )
  )
)

;; Validates individual genetic marker format compliance
(define-private (validate-single-marker (marker (string-ascii 40)))
  (and 
    (> (len marker) u0)
    (< (len marker) u41)
  )
)

;; ===============================
;; PUBLIC INTERFACE OPERATIONS
;; ===============================

;; Comprehensive specimen data retrieval for display purposes
(define-public (display-specimen-details (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-database { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Format specimen information for user interface presentation
    (ok {
      display-category: "Specimen Details View",
      scientific-designation: (get scientific-designation specimen-data),
      specimen-guardian: (get specimen-guardian specimen-data),
      research-notes: (get research-notes specimen-data),
      genetic-identifiers: (get genetic-identifiers specimen-data)
    })
  )
)

;; Primary specimen registration function with comprehensive validation
(define-public (register-new-specimen (designation (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Comprehensive input validation according to scientific standards
    (asserts! (> (len designation) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len designation) u81) ERROR_INVALID_NOMENCLATURE)
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENT)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENT)
    (asserts! (> (len notes) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len notes) u257) ERROR_INVALID_NOMENCLATURE)
    (asserts! (validate-genetic-markers markers) ERROR_INVALID_NOMENCLATURE)

    ;; Commit specimen data to distributed database
    (map-insert specimen-database
      { specimen-id: specimen-id }
      {
        scientific-designation: designation,
        specimen-guardian: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        research-notes: notes,
        genetic-identifiers: markers
      }
    )

    ;; Initialize default access permissions for specimen guardian
    (map-insert researcher-permissions
      { specimen-id: specimen-id, researcher-address: tx-sender }
      { access-granted: true }
    )

    ;; Update global specimen identification counter
    (var-set specimen-counter specimen-id)
    (ok specimen-id)
  )
)

;; Alternative specimen registration implementation with identical functionality
(define-public (create-specimen-entry (designation (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific nomenclature validation protocols
    (asserts! (> (len designation) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len designation) u81) ERROR_INVALID_NOMENCLATURE)
    ;; Morphometric data validation requirements
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENT)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENT)
    ;; Research annotation validation standards
    (asserts! (> (len notes) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len notes) u257) ERROR_INVALID_NOMENCLATURE)
    ;; Genetic marker validation protocols
    (asserts! (validate-genetic-markers markers) ERROR_INVALID_NOMENCLATURE)

    ;; Store specimen information in blockchain registry
    (map-insert specimen-database
      { specimen-id: specimen-id }
      {
        scientific-designation: designation,
        specimen-guardian: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        research-notes: notes,
        genetic-identifiers: markers
      }
    )

    ;; Establish initial guardian access privileges
    (map-insert researcher-permissions
      { specimen-id: specimen-id, researcher-address: tx-sender }
      { access-granted: true }
    )

    ;; Increment specimen identification sequence
    (var-set specimen-counter specimen-id)
    (ok specimen-id)
  )
)

;; Specimen record modification function with authorization checks
(define-public (update-specimen-record (specimen-id uint) (new-designation (string-ascii 80)) (new-measurements uint) (new-notes (string-ascii 256)) (new-markers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-database { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and user has modification authority
    (asserts! (specimen-record-exists specimen-id) ERROR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-guardian specimen-data) tx-sender) ERROR_INSUFFICIENT_PRIVILEGES)

    ;; Validate updated specimen information
    (asserts! (> (len new-designation) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len new-designation) u81) ERROR_INVALID_NOMENCLATURE)
    (asserts! (> new-measurements u0) ERROR_INVALID_MEASUREMENT)
    (asserts! (< new-measurements u2000000000) ERROR_INVALID_MEASUREMENT)
    (asserts! (> (len new-notes) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len new-notes) u257) ERROR_INVALID_NOMENCLATURE)
    (asserts! (validate-genetic-markers new-markers) ERROR_INVALID_NOMENCLATURE)

    ;; Apply modifications to specimen record
    (map-set specimen-database
      { specimen-id: specimen-id }
      (merge specimen-data { 
        scientific-designation: new-designation, 
        measurement-data: new-measurements, 
        research-notes: new-notes, 
        genetic-identifiers: new-markers 
      })
    )
    (ok true)
  )
)

;; Specimen removal function with proper authorization verification
(define-public (remove-specimen-entry (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-database { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and user has deletion authority
    (asserts! (specimen-record-exists specimen-id) ERROR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-guardian specimen-data) tx-sender) ERROR_INSUFFICIENT_PRIVILEGES)

    ;; Execute permanent specimen record removal
    (map-delete specimen-database { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL OPTIMIZATIONS
;; ===============================

;; Efficient specimen data query with minimal computational cost
(define-public (fetch-specimen-summary (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-database { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen metrics with optimized gas usage
    (ok {
      scientific-designation: (get scientific-designation specimen-data),
      specimen-guardian: (get specimen-guardian specimen-data),
      measurement-data: (get measurement-data specimen-data)
    })
  )
)

;; Complete specimen visualization data assembly function
(define-public (assemble-specimen-display (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-database { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Generate comprehensive display package for research interface
    (ok {
      designation: (get scientific-designation specimen-data),
      guardian: (get specimen-guardian specimen-data),
      measurements: (get measurement-data specimen-data),
      notes: (get research-notes specimen-data),
      markers: (get genetic-identifiers specimen-data)
    })
  )
)

;; Minimal specimen identifier query for citation purposes
(define-public (get-specimen-basics (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-database { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Provide essential taxonomic information with maximum efficiency
    (ok {
      scientific-designation: (get scientific-designation specimen-data),
      specimen-guardian: (get specimen-guardian specimen-data)
    })
  )
)

;; Research notes extraction function for academic purposes
(define-public (extract-research-notes (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-database { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    (ok (get research-notes specimen-data))
  )
)

;; Comprehensive parameter validation utility for specimen registration
(define-public (verify-registration-parameters (designation (string-ascii 80)) (measurements uint) (notes (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (begin
    ;; Scientific nomenclature compliance verification
    (asserts! (> (len designation) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len designation) u81) ERROR_INVALID_NOMENCLATURE)
    ;; Morphometric measurement range validation
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENT)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENT)
    ;; Research annotation format verification
    (asserts! (> (len notes) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len notes) u257) ERROR_INVALID_NOMENCLATURE)
    ;; Genetic marker standard compliance check
    (asserts! (validate-genetic-markers markers) ERROR_INVALID_NOMENCLATURE)
    (ok true)
  )
)

