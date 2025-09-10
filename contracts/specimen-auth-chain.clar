;; Specimen-Authenticity-Blockchain-Framework
;; Decentralized botanical specimen authentication and research collaboration platform
;; Implements immutable specimen records with granular access control mechanisms
;; Supports scientific research workflows through blockchain-based provenance tracking

;; ===============================
;; ERROR DEFINITIONS AND CONSTANTS
;; ===============================

(define-constant ERROR_UNAUTHORIZED_ACCESS (err u800))
(define-constant ERROR_SPECIMEN_NOT_FOUND (err u801))
(define-constant ERROR_DUPLICATE_SPECIMEN (err u802))
(define-constant ERROR_INVALID_NOMENCLATURE (err u803))
(define-constant ERROR_INVALID_MEASUREMENTS (err u804))
(define-constant ERROR_ACCESS_DENIED (err u805))
(define-constant CONTRACT_ADMINISTRATOR tx-sender)

;; ===============================
;; STORAGE STRUCTURES
;; ===============================

;; Core specimen repository with comprehensive botanical metadata
(define-map botanical-specimen-registry
  { specimen-id: uint }
  {
    scientific-name: (string-ascii 80),
    specimen-curator: principal,
    measurement-data: uint,
    registration-block: uint,
    scientific-description: (string-ascii 256),
    molecular-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research collaboration access control matrix
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { has-access: bool }
)

;; Global specimen counter for unique identification
(define-data-var specimen-counter uint u0)

;; ===============================
;; PRIVATE VALIDATION FUNCTIONS
;; ===============================

;; Verifies specimen record exists in the registry
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-specimen-registry { specimen-id: specimen-id }))
)

;; Validates molecular identifier list against scientific standards
(define-private (validate-molecular-markers (identifiers (list 8 (string-ascii 40))))
  (and
    (> (len identifiers) u0)
    (<= (len identifiers) u8)
    (is-eq (len (filter validate-single-marker identifiers)) (len identifiers))
  )
)

;; Confirms user authority as specimen curator
(define-private (verify-curator-authority (specimen-id uint) (user principal))
  (match (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    specimen-record (is-eq (get specimen-curator specimen-record) user)
    false
  )
)

;; Extracts measurement value from specimen record
(define-private (get-specimen-measurement (specimen-id uint))
  (default-to u0 
    (get measurement-data 
      (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    )
  )
)

;; Validates individual molecular marker format
(define-private (validate-single-marker (marker (string-ascii 40)))
  (and 
    (> (len marker) u0)
    (< (len marker) u41)
  )
)

;; ===============================
;; SPECIMEN REGISTRATION FUNCTIONS
;; ===============================

;; Primary specimen registration with full botanical metadata
(define-public (register-botanical-specimen (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (molecular-data (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Validate scientific nomenclature parameters
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_NOMENCLATURE)

    ;; Validate morphometric measurement ranges
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENTS)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENTS)

    ;; Validate scientific description content
    (asserts! (> (len description) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len description) u257) ERROR_INVALID_NOMENCLATURE)

    ;; Validate molecular identifier format
    (asserts! (validate-molecular-markers molecular-data) ERROR_INVALID_NOMENCLATURE)

    ;; Create permanent specimen record
    (map-insert botanical-specimen-registry
      { specimen-id: new-specimen-id }
      {
        scientific-name: scientific-name,
        specimen-curator: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        scientific-description: description,
        molecular-identifiers: molecular-data
      }
    )

    ;; Grant initial access permissions to registrant
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { has-access: true }
    )

    ;; Update global specimen counter
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen registration implementation
(define-public (create-specimen-record (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (molecular-data (list 8 (string-ascii 40))))
  (let
    (
      (next-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific name validation checks
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_NOMENCLATURE)

    ;; Measurement data validation checks
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENTS)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENTS)

    ;; Description content validation checks
    (asserts! (> (len description) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len description) u257) ERROR_INVALID_NOMENCLATURE)

    ;; Molecular data validation checks
    (asserts! (validate-molecular-markers molecular-data) ERROR_INVALID_NOMENCLATURE)

    ;; Insert new specimen into registry
    (map-insert botanical-specimen-registry
      { specimen-id: next-specimen-id }
      {
        scientific-name: scientific-name,
        specimen-curator: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        scientific-description: description,
        molecular-identifiers: molecular-data
      }
    )

    ;; Initialize curator access permissions
    (map-insert research-access-permissions
      { specimen-id: next-specimen-id, researcher: tx-sender }
      { has-access: true }
    )

    ;; Increment specimen identifier sequence
    (var-set specimen-counter next-specimen-id)
    (ok next-specimen-id)
  )
)

;; ===============================
;; SPECIMEN MANAGEMENT FUNCTIONS
;; ===============================

;; Updates existing specimen with revised scientific information
(define-public (update-specimen-metadata (specimen-id uint) (updated-name (string-ascii 80)) (updated-measurements uint) (updated-description (string-ascii 256)) (updated-molecular-data (list 8 (string-ascii 40))))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and user has curator privileges
    (asserts! (specimen-record-exists specimen-id) ERROR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator specimen-record) tx-sender) ERROR_ACCESS_DENIED)

    ;; Validate updated scientific name
    (asserts! (> (len updated-name) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len updated-name) u81) ERROR_INVALID_NOMENCLATURE)

    ;; Validate updated measurements
    (asserts! (> updated-measurements u0) ERROR_INVALID_MEASUREMENTS)
    (asserts! (< updated-measurements u2000000000) ERROR_INVALID_MEASUREMENTS)

    ;; Validate updated description
    (asserts! (> (len updated-description) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len updated-description) u257) ERROR_INVALID_NOMENCLATURE)

    ;; Validate updated molecular data
    (asserts! (validate-molecular-markers updated-molecular-data) ERROR_INVALID_NOMENCLATURE)

    ;; Apply updates to specimen record
    (map-set botanical-specimen-registry
      { specimen-id: specimen-id }
      (merge specimen-record { 
        scientific-name: updated-name, 
        measurement-data: updated-measurements, 
        scientific-description: updated-description, 
        molecular-identifiers: updated-molecular-data 
      })
    )
    (ok true)
  )
)

;; Removes specimen from the registry
(define-public (remove-specimen-record (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and user has removal authority
    (asserts! (specimen-record-exists specimen-id) ERROR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator specimen-record) tx-sender) ERROR_ACCESS_DENIED)

    ;; Delete specimen from registry
    (map-delete botanical-specimen-registry { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL FUNCTIONS
;; ===============================

;; Retrieves basic specimen information for efficient queries
(define-public (get-specimen-basic-info (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Return essential specimen data with minimal gas cost
    (ok {
      scientific-name: (get scientific-name specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      measurement-data: (get measurement-data specimen-record)
    })
  )
)

;; Creates comprehensive specimen visualization data
(define-public (create-specimen-display (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Generate complete specimen visualization package
    (ok {
      name: (get scientific-name specimen-record),
      curator: (get specimen-curator specimen-record),
      measurements: (get measurement-data specimen-record),
      description: (get scientific-description specimen-record),
      molecular-data: (get molecular-identifiers specimen-record)
    })
  )
)

;; Minimal specimen data retrieval for citations
(define-public (get-specimen-citation-data (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Return citation-ready minimal specimen information
    (ok {
      scientific-name: (get scientific-name specimen-record),
      specimen-curator: (get specimen-curator specimen-record)
    })
  )
)

;; Extracts scientific description field only
(define-public (get-specimen-description (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    (ok (get scientific-description specimen-record))
  )
)

;; Creates formatted specimen display for user interfaces
(define-public (format-specimen-display (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Format specimen data for interface presentation
    (ok {
      display-section: "Botanical Specimen Information",
      scientific-name: (get scientific-name specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      scientific-description: (get scientific-description specimen-record),
      molecular-identifiers: (get molecular-identifiers specimen-record)
    })
  )
)

;; ===============================
;; VALIDATION AND UTILITY FUNCTIONS
;; ===============================

;; Validates all parameters for specimen registration
(define-public (validate-registration-data (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (molecular-data (list 8 (string-ascii 40))))
  (begin
    ;; Check scientific nomenclature compliance
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_NOMENCLATURE)

    ;; Check measurement data validity
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENTS)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENTS)

    ;; Check description content requirements
    (asserts! (> (len description) u0) ERROR_INVALID_NOMENCLATURE)
    (asserts! (< (len description) u257) ERROR_INVALID_NOMENCLATURE)

    ;; Check molecular identifier standards
    (asserts! (validate-molecular-markers molecular-data) ERROR_INVALID_NOMENCLATURE)
    (ok true)
  )
)

