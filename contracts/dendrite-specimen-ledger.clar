;; Dendrite Specimen Ledger Protocol
;; Advanced cryptographic registry for biological specimen documentation and verification
;; Implements decentralized specimen tracking with multi-tier authorization controls
;; Enables distributed botanical research coordination through immutable data structures

;; ===============================
;; ERROR CODE DEFINITIONS
;; ===============================

;; Protocol error constants for transaction validation
(define-constant ERR_INVALID_CREDENTIALS (err u400))
(define-constant ERR_SPECIMEN_NOT_FOUND (err u401))
(define-constant ERR_DUPLICATE_REGISTRATION (err u402))
(define-constant ERR_MALFORMED_TAXONOMY_DATA (err u403))
(define-constant ERR_BIOMETRIC_OUT_OF_RANGE (err u404))
(define-constant ERR_ACCESS_DENIED (err u405))

;; Protocol administration authority
(define-constant SYSTEM_ADMINISTRATOR tx-sender)

;; ===============================
;; STORAGE ARCHITECTURE
;; ===============================

;; Sequential specimen identifier tracking mechanism
(define-data-var specimen-counter uint u0)

;; Core specimen registry with comprehensive metadata storage
(define-map specimen-registry-database
  { specimen-id: uint }
  {
    scientific-designation: (string-ascii 80),
    curator-principal: principal,
    biometric-measurement: uint,
    registration-epoch: uint,
    scientific-description: (string-ascii 256),
    molecular-identifiers: (list 8 (string-ascii 40))
  }
)

;; Access control matrix for collaborative specimen research
(define-map research-authorization-grid
  { specimen-id: uint, researcher: principal }
  { read-permission: bool }
)

;; ===============================
;; INTERNAL VALIDATION UTILITIES
;; ===============================

;; Validates presence of specimen record in registry database
(define-private (specimen-record-exists (target-specimen-id uint))
  (is-some (map-get? specimen-registry-database { specimen-id: target-specimen-id }))
)

;; Verifies molecular identifier compliance with international standards
(define-private (validate-molecular-markers (marker-collection (list 8 (string-ascii 40))))
  (and
    (> (len marker-collection) u0)
    (<= (len marker-collection) u8)
    (is-eq (len (filter validate-single-marker marker-collection)) (len marker-collection))
  )
)

;; Individual molecular marker validation routine
(define-private (validate-single-marker (single-marker (string-ascii 40)))
  (and 
    (> (len single-marker) u0)
    (< (len single-marker) u41)
  )
)

;; Curator authority verification for specimen management
(define-private (verify-curator-authority (target-specimen-id uint) (requesting-principal principal))
  (match (map-get? specimen-registry-database { specimen-id: target-specimen-id })
    specimen-data (is-eq (get curator-principal specimen-data) requesting-principal)
    false
  )
)

;; Biometric data extraction from specimen registry
(define-private (get-specimen-biometrics (target-specimen-id uint))
  (default-to u0 
    (get biometric-measurement 
      (map-get? specimen-registry-database { specimen-id: target-specimen-id })
    )
  )
)

;; ===============================
;; SPECIMEN MANAGEMENT OPERATIONS
;; ===============================

;; Registers new biological specimen with complete metadata package
(define-public (register-biological-specimen (taxonomy-name (string-ascii 80)) (biometric-data uint) (description (string-ascii 256)) (molecular-markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Taxonomy name validation according to scientific nomenclature
    (asserts! (> (len taxonomy-name) u0) ERR_MALFORMED_TAXONOMY_DATA)
    (asserts! (< (len taxonomy-name) u81) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Biometric measurement range verification
    (asserts! (> biometric-data u0) ERR_BIOMETRIC_OUT_OF_RANGE)
    (asserts! (< biometric-data u2000000000) ERR_BIOMETRIC_OUT_OF_RANGE)

    ;; Scientific description validation
    (asserts! (> (len description) u0) ERR_MALFORMED_TAXONOMY_DATA)
    (asserts! (< (len description) u257) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Molecular marker validation
    (asserts! (validate-molecular-markers molecular-markers) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Commit specimen to immutable registry
    (map-insert specimen-registry-database
      { specimen-id: new-specimen-id }
      {
        scientific-designation: taxonomy-name,
        curator-principal: tx-sender,
        biometric-measurement: biometric-data,
        registration-epoch: block-height,
        scientific-description: description,
        molecular-identifiers: molecular-markers
      }
    )

    ;; Initialize curator access privileges
    (map-insert research-authorization-grid
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { read-permission: true }
    )

    ;; Update specimen sequence tracker
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen registration interface with equivalent functionality
(define-public (catalog-scientific-specimen (taxonomy-name (string-ascii 80)) (biometric-data uint) (description (string-ascii 256)) (molecular-markers (list 8 (string-ascii 40))))
  (let
    (
      (assigned-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific naming convention validation
    (asserts! (> (len taxonomy-name) u0) ERR_MALFORMED_TAXONOMY_DATA)
    (asserts! (< (len taxonomy-name) u81) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Biometric bounds checking
    (asserts! (> biometric-data u0) ERR_BIOMETRIC_OUT_OF_RANGE)
    (asserts! (< biometric-data u2000000000) ERR_BIOMETRIC_OUT_OF_RANGE)

    ;; Description length validation
    (asserts! (> (len description) u0) ERR_MALFORMED_TAXONOMY_DATA)
    (asserts! (< (len description) u257) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Molecular identifier verification
    (asserts! (validate-molecular-markers molecular-markers) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Insert verified specimen into blockchain registry
    (map-insert specimen-registry-database
      { specimen-id: assigned-specimen-id }
      {
        scientific-designation: taxonomy-name,
        curator-principal: tx-sender,
        biometric-measurement: biometric-data,
        registration-epoch: block-height,
        scientific-description: description,
        molecular-identifiers: molecular-markers
      }
    )

    ;; Establish curator permissions
    (map-insert research-authorization-grid
      { specimen-id: assigned-specimen-id, researcher: tx-sender }
      { read-permission: true }
    )

    ;; Increment global specimen counter
    (var-set specimen-counter assigned-specimen-id)
    (ok assigned-specimen-id)
  )
)

;; Updates existing specimen record with revised scientific information
(define-public (modify-specimen-metadata (target-specimen-id uint) (updated-taxonomy (string-ascii 80)) (updated-biometrics uint) (updated-description (string-ascii 256)) (updated-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-specimen-data (unwrap! (map-get? specimen-registry-database { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Registry existence verification
    (asserts! (specimen-record-exists target-specimen-id) ERR_SPECIMEN_NOT_FOUND)

    ;; Curator authorization check
    (asserts! (is-eq (get curator-principal current-specimen-data) tx-sender) ERR_ACCESS_DENIED)

    ;; Updated taxonomy validation
    (asserts! (> (len updated-taxonomy) u0) ERR_MALFORMED_TAXONOMY_DATA)
    (asserts! (< (len updated-taxonomy) u81) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Updated biometric validation
    (asserts! (> updated-biometrics u0) ERR_BIOMETRIC_OUT_OF_RANGE)
    (asserts! (< updated-biometrics u2000000000) ERR_BIOMETRIC_OUT_OF_RANGE)

    ;; Updated description validation
    (asserts! (> (len updated-description) u0) ERR_MALFORMED_TAXONOMY_DATA)
    (asserts! (< (len updated-description) u257) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Updated molecular markers validation
    (asserts! (validate-molecular-markers updated-markers) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Apply metadata revisions to specimen record
    (map-set specimen-registry-database
      { specimen-id: target-specimen-id }
      (merge current-specimen-data { 
        scientific-designation: updated-taxonomy, 
        biometric-measurement: updated-biometrics, 
        scientific-description: updated-description, 
        molecular-identifiers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen from active registry database
(define-public (remove-specimen-record (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-registry-database { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists in registry
    (asserts! (specimen-record-exists target-specimen-id) ERR_SPECIMEN_NOT_FOUND)

    ;; Verify removal authorization
    (asserts! (is-eq (get curator-principal specimen-data) tx-sender) ERR_ACCESS_DENIED)

    ;; Execute permanent specimen removal
    (map-delete specimen-registry-database { specimen-id: target-specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL INTERFACES
;; ===============================

;; Generates complete specimen visualization data structure
(define-public (create-specimen-visualization (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-registry-database { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Construct comprehensive visualization package
    (ok {
      visualization-header: "Specimen Registry Visualization Interface",
      scientific-designation: (get scientific-designation specimen-data),
      curator-principal: (get curator-principal specimen-data),
      scientific-description: (get scientific-description specimen-data),
      molecular-identifiers: (get molecular-identifiers specimen-data)
    })
  )
)

;; Optimized specimen data retrieval for minimal gas consumption
(define-public (fetch-specimen-essentials (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-registry-database { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen identification data
    (ok {
      scientific-designation: (get scientific-designation specimen-data),
      curator-principal: (get curator-principal specimen-data),
      biometric-measurement: (get biometric-measurement specimen-data)
    })
  )
)

;; High-efficiency specimen query for citation purposes
(define-public (retrieve-specimen-citation (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-registry-database { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Provide minimal citation-ready information
    (ok {
      scientific-designation: (get scientific-designation specimen-data),
      curator-principal: (get curator-principal specimen-data)
    })
  )
)

;; Comprehensive specimen data assembly for research applications
(define-public (assemble-research-dataset (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-registry-database { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Generate complete research data package
    (ok {
      taxonomy: (get scientific-designation specimen-data),
      curator: (get curator-principal specimen-data),
      biometrics: (get biometric-measurement specimen-data),
      description: (get scientific-description specimen-data),
      markers: (get molecular-identifiers specimen-data)
    })
  )
)

;; Extracts scientific description field for taxonomic analysis
(define-public (get-scientific-description (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-registry-database { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (ok (get scientific-description specimen-data))
  )
)

;; ===============================
;; VALIDATION AND VERIFICATION
;; ===============================

;; Comprehensive parameter validation for specimen registration
(define-public (verify-registration-parameters (taxonomy-name (string-ascii 80)) (biometric-data uint) (description (string-ascii 256)) (molecular-markers (list 8 (string-ascii 40))))
  (begin
    ;; Taxonomic nomenclature verification
    (asserts! (> (len taxonomy-name) u0) ERR_MALFORMED_TAXONOMY_DATA)
    (asserts! (< (len taxonomy-name) u81) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Biometric measurement validation
    (asserts! (> biometric-data u0) ERR_BIOMETRIC_OUT_OF_RANGE)
    (asserts! (< biometric-data u2000000000) ERR_BIOMETRIC_OUT_OF_RANGE)

    ;; Scientific description verification
    (asserts! (> (len description) u0) ERR_MALFORMED_TAXONOMY_DATA)
    (asserts! (< (len description) u257) ERR_MALFORMED_TAXONOMY_DATA)

    ;; Molecular marker compliance validation
    (asserts! (validate-molecular-markers molecular-markers) ERR_MALFORMED_TAXONOMY_DATA)
    (ok true)
  )
)

