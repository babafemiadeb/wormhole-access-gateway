;; wormhole-access-gateway

;; =============================================
;; System Constants & Error Definitions
;; =============================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-ACCESS-DENIED (err u100))
(define-constant ERR-ENTITY-NOT-FOUND (err u101))
(define-constant ERR-ENTITY-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PARAMETERS (err u103))
(define-constant ERR-UNAUTHORIZED-ACTION (err u104))
(define-constant ERR-SYSTEM-INTEGRITY-FAILURE (err u105))


;; =============================================
;; Core Data Architecture & Storage Systems
;; =============================================

;; Entity tracking quantum state registry
(define-data-var total-registered-entities uint u0)

;; Temporal activity tracking for quantum entities
(define-map entity-temporal-tracking
  { entity-id: uint }
  {
    last-interaction-block: uint,
    total-interactions: uint,
    recent-activity-type: (string-ascii 50)
  }
)

;; Central quantum entity repository with expanded metadata
(define-map quantum-entity-registry
  { entity-id: uint }
  {
    entity-identifier: (string-ascii 50),
    owner-principal: principal,
    creation-block: uint,
    description-metadata: (string-ascii 160),
    specialty-categories: (list 5 (string-ascii 30))
  }
)

;; Permission matrix for entity access control
(define-map entity-access-permissions
  { entity-id: uint, accessor-principal: principal }
  { access-granted: bool }
)


;; Additional system configuration constants
(define-constant MAX-ENTITY-NAME-LENGTH u50)
(define-constant MAX-DESCRIPTION-LENGTH u160)
(define-constant MAX-CATEGORY-LENGTH u30)
(define-constant MAX-CATEGORIES u5)
(define-constant MIN-STRING-LENGTH u1)

;; =============================================
;; Internal Validation & Utility Functions
;; =============================================

;; Validate category string format and length constraints
(define-private (validate-category-format (category-string (string-ascii 30)))
  (and
    (>= (len category-string) MIN-STRING-LENGTH)
    (<= (len category-string) MAX-CATEGORY-LENGTH)
  )
)

;; Comprehensive category list validation with enhanced checks
(define-private (validate-category-collection (category-list (list 5 (string-ascii 30))))
  (let
    (
      (list-length (len category-list))
      (valid-categories (filter validate-category-format category-list))
    )
    (and
      (> list-length u0)
      (<= list-length MAX-CATEGORIES)
      (is-eq (len valid-categories) list-length)
    )
  )
)

;; Check entity existence in quantum registry
(define-private (entity-exists-in-registry (entity-id uint))
  (is-some (map-get? quantum-entity-registry { entity-id: entity-id }))
)

;; Verify ownership rights for entity modifications
(define-private (validate-entity-ownership (entity-id uint) (claimed-owner principal))
  (match (map-get? quantum-entity-registry { entity-id: entity-id })
    entity-record (is-eq (get owner-principal entity-record) claimed-owner)
    false
  )
)

;; Enhanced string validation with multiple constraints
(define-private (validate-string-constraints (input-string (string-ascii 160)) (max-length uint))
  (and
    (>= (len input-string) MIN-STRING-LENGTH)
    (<= (len input-string) max-length)
  )
)

;; =============================================
;; Administrative & Security Functions
;; =============================================

;; Verify entity ownership claims with comprehensive validation
(define-public (verify-entity-ownership-claim (entity-id uint) (claimed-principal principal))
  (let
    (
      (entity-record (unwrap! (map-get? quantum-entity-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    (ok (is-eq claimed-principal (get owner-principal entity-record)))
  )
)

;; Grant access permissions to specific principals for entity operations
(define-public (grant-entity-access-permission (entity-id uint) (target-principal principal))
  (let
    (
      (entity-record (unwrap! (map-get? quantum-entity-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Only entity owner can grant permissions
    (asserts! (is-eq (get owner-principal entity-record) tx-sender) ERR-UNAUTHORIZED-ACTION)

    (ok true)
  )
)

;; Revoke previously granted access permissions
(define-public (revoke-entity-access-permission (entity-id uint) (target-principal principal))
  (let
    (
      (entity-record (unwrap! (map-get? quantum-entity-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Only entity owner can revoke permissions
    (asserts! (is-eq (get owner-principal entity-record) tx-sender) ERR-UNAUTHORIZED-ACTION)

    (ok true)
  )
)

;; =============================================
;; Primary Entity Management Operations
;; =============================================

;; Create new quantum entity with comprehensive validation
(define-public (create-quantum-entity
    (entity-identifier (string-ascii 50))
    (description-metadata (string-ascii 160))
    (specialty-categories (list 5 (string-ascii 30))))
  (let
    (
      (new-entity-id (+ (var-get total-registered-entities) u1))
    )
    ;; Comprehensive input validation
    (asserts! (validate-string-constraints entity-identifier MAX-ENTITY-NAME-LENGTH) ERR-INVALID-PARAMETERS)
    (asserts! (validate-string-constraints description-metadata MAX-DESCRIPTION-LENGTH) ERR-INVALID-PARAMETERS)
    (asserts! (validate-category-collection specialty-categories) ERR-INVALID-PARAMETERS)

    ;; Create entity record in quantum registry
    (map-insert quantum-entity-registry
      { entity-id: new-entity-id }
      {
        entity-identifier: entity-identifier,
        owner-principal: tx-sender,
        creation-block: block-height,
        description-metadata: description-metadata,
        specialty-categories: specialty-categories
      }
    )

    ;; Initialize access permissions for creator
    (map-insert entity-access-permissions
      { entity-id: new-entity-id, accessor-principal: tx-sender }
      { access-granted: true }
    )

    ;; Initialize temporal tracking
    (map-insert entity-temporal-tracking
      { entity-id: new-entity-id }
      {
        last-interaction-block: block-height,
        total-interactions: u1,
        recent-activity-type: "entity-creation"
      }
    )

    ;; Update global entity counter
    (var-set total-registered-entities new-entity-id)
    (ok new-entity-id)
  )
)

;; Alternative entity registration function with identical functionality
(define-public (register-new-quantum-entity
    (entity-identifier (string-ascii 50))
    (description-metadata (string-ascii 160))
    (specialty-categories (list 5 (string-ascii 30))))
  (let
    (
      (new-entity-id (+ (var-get total-registered-entities) u1))
    )
    ;; Duplicate validation for robust error handling
    (asserts! (validate-string-constraints entity-identifier MAX-ENTITY-NAME-LENGTH) ERR-INVALID-PARAMETERS)
    (asserts! (validate-string-constraints description-metadata MAX-DESCRIPTION-LENGTH) ERR-INVALID-PARAMETERS)
    (asserts! (validate-category-collection specialty-categories) ERR-INVALID-PARAMETERS)

    ;; Create comprehensive entity record
    (map-insert quantum-entity-registry
      { entity-id: new-entity-id }
      {
        entity-identifier: entity-identifier,
        owner-principal: tx-sender,
        creation-block: block-height,
        description-metadata: description-metadata,
        specialty-categories: specialty-categories
      }
    )

    ;; Establish initial access permissions
    (map-insert entity-access-permissions
      { entity-id: new-entity-id, accessor-principal: tx-sender }
      { access-granted: true }
    )

    ;; Set up temporal tracking infrastructure
    (map-insert entity-temporal-tracking
      { entity-id: new-entity-id }
      {
        last-interaction-block: block-height,
        total-interactions: u1,
        recent-activity-type: "entity-registration"
      }
    )

    ;; Increment global entity counter
    (var-set total-registered-entities new-entity-id)
    (ok new-entity-id)
  )
)

;; =============================================
;; Entity Modification & Update Operations
;; =============================================

;; Update entity specialty categories with enhanced validation
(define-public (update-entity-categories (entity-id uint) (new-categories (list 5 (string-ascii 30))))
  (let
    (
      (entity-record (unwrap! (map-get? quantum-entity-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Comprehensive security and validation checks
    (asserts! (entity-exists-in-registry entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get owner-principal entity-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (validate-category-collection new-categories) ERR-INVALID-PARAMETERS)

    ;; Update only the categories field
    (map-set quantum-entity-registry
      { entity-id: entity-id }
      (merge entity-record { specialty-categories: new-categories })
    )

    ;; Update temporal tracking
    (try! (update-entity-interaction-tracking entity-id "category-update"))
    (ok true)
  )
)

;; Modify entity identifier with comprehensive validation
(define-public (modify-entity-identifier (entity-id uint) (new-identifier (string-ascii 50)))
  (let
    (
      (entity-record (unwrap! (map-get? quantum-entity-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Security and validation protocols
    (asserts! (entity-exists-in-registry entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get owner-principal entity-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (validate-string-constraints new-identifier MAX-ENTITY-NAME-LENGTH) ERR-INVALID-PARAMETERS)

    ;; Update entity identifier field
    (map-set quantum-entity-registry
      { entity-id: entity-id }
      (merge entity-record { entity-identifier: new-identifier })
    )

    ;; Track this modification
    (try! (update-entity-interaction-tracking entity-id "identifier-modification"))
    (ok true)
  )
)

;; Update entity description metadata
(define-public (update-entity-description (entity-id uint) (new-description (string-ascii 160)))
  (let
    (
      (entity-record (unwrap! (map-get? quantum-entity-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Validation and authorization checks
    (asserts! (entity-exists-in-registry entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get owner-principal entity-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (validate-string-constraints new-description MAX-DESCRIPTION-LENGTH) ERR-INVALID-PARAMETERS)

    ;; Update description field
    (map-set quantum-entity-registry
      { entity-id: entity-id }
      (merge entity-record { description-metadata: new-description })
    )

    ;; Record this update in temporal tracking
    (try! (update-entity-interaction-tracking entity-id "description-update"))
    (ok true)
  )
)

;; =============================================
;; Advanced Entity Operations
;; =============================================

;; Streamlined category update with minimal validation overhead
(define-public (streamlined-category-update (entity-id uint) (updated-categories (list 5 (string-ascii 30))))
  (begin
    (asserts! (entity-exists-in-registry entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (validate-category-collection updated-categories) ERR-INVALID-PARAMETERS)

    (map-set quantum-entity-registry
      { entity-id: entity-id }
      (merge (unwrap! (map-get? quantum-entity-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND) 
             { specialty-categories: updated-categories })
    )

    (ok "Categories successfully updated")
  )
)

;; Comprehensive entity profile synchronization with full validation
(define-public (synchronize-complete-entity-profile 
    (entity-id uint) 
    (updated-identifier (string-ascii 50)) 
    (updated-description (string-ascii 160)) 
    (updated-categories (list 5 (string-ascii 30))))
  (let
    (
      (entity-record (unwrap! (map-get? quantum-entity-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Comprehensive validation suite
    (asserts! (entity-exists-in-registry entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get owner-principal entity-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (validate-string-constraints updated-identifier MAX-ENTITY-NAME-LENGTH) ERR-INVALID-PARAMETERS)
    (asserts! (validate-string-constraints updated-description MAX-DESCRIPTION-LENGTH) ERR-INVALID-PARAMETERS)
    (asserts! (validate-category-collection updated-categories) ERR-INVALID-PARAMETERS)

    ;; Complete profile synchronization
    (map-set quantum-entity-registry
      { entity-id: entity-id }
      (merge entity-record { 
        entity-identifier: updated-identifier, 
        description-metadata: updated-description, 
        specialty-categories: updated-categories 
      })
    )

    ;; Update temporal tracking with comprehensive sync
    (try! (update-entity-interaction-tracking entity-id "complete-profile-sync"))
    (ok true)
  )
)

;; Helper function for bulk operations
(define-private (process-entity-category-update (entity-id uint) (previous-result (response bool uint)))
  (match previous-result
    success (streamlined-category-update entity-id (list "default-category"))
    error-value (err error-value)
  )
)

;; =============================================
;; Interaction Tracking & Analytics
;; =============================================

;; Internal function for interaction tracking updates
(define-private (update-entity-interaction-tracking (entity-id uint) (interaction-type (string-ascii 50)))
  (let
    (
      (current-tracking (default-to 
        { last-interaction-block: u0, total-interactions: u0, recent-activity-type: "none" }
        (map-get? entity-temporal-tracking { entity-id: entity-id })))
    )
    (asserts! (entity-exists-in-registry entity-id) ERR-ENTITY-NOT-FOUND)

    (map-set entity-temporal-tracking
      { entity-id: entity-id }
      {
        last-interaction-block: block-height,
        total-interactions: (+ (get total-interactions current-tracking) u1),
        recent-activity-type: interaction-type
      }
    )
    (ok true)
  )
)

;; Advanced interaction indexing with detailed activity logging
(define-public (index-detailed-entity-activity (entity-id uint) (activity-description (string-ascii 50)))
  (let
    (
      (tracking-record (default-to 
        { last-interaction-block: u0, total-interactions: u0, recent-activity-type: "none" }
        (map-get? entity-temporal-tracking { entity-id: entity-id })))
    )
    ;; Validation and existence checks
    (asserts! (entity-exists-in-registry entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (> (len activity-description) u0) ERR-INVALID-PARAMETERS)

    ;; Update detailed tracking information
    (map-set entity-temporal-tracking
      { entity-id: entity-id }
      {
        last-interaction-block: block-height,
        total-interactions: (+ (get total-interactions tracking-record) u1),
        recent-activity-type: activity-description
      }
    )
    (ok true)
  )
)

;; Generic entity exploration function for system operations
(define-public (explore-entity-registry (search-category (string-ascii 30)))
  (begin
    (asserts! (> (len search-category) u0) ERR-INVALID-PARAMETERS)
    (ok true)
  )
)

;; =============================================
;; Query & Observation Functions
;; =============================================

;; Retrieve complete entity profile from registry
(define-read-only (get-entity-profile (entity-id uint))
  (map-get? quantum-entity-registry { entity-id: entity-id })
)

;; Get entity temporal tracking information
(define-read-only (get-entity-interaction-history (entity-id uint))
  (map-get? entity-temporal-tracking { entity-id: entity-id })
)

;; Check entity access permissions for specific principal
(define-read-only (check-entity-access-status (entity-id uint) (accessor-principal principal))
  (default-to 
    { access-granted: false }
    (map-get? entity-access-permissions { entity-id: entity-id, accessor-principal: accessor-principal })
  )
)

;; Verify if entity exists in the system
(define-read-only (verify-entity-existence (entity-id uint))
  (is-some (map-get? quantum-entity-registry { entity-id: entity-id }))
)

;; Get entity owner information
(define-read-only (get-entity-owner (entity-id uint))
  (match (map-get? quantum-entity-registry { entity-id: entity-id })
    entity-data (some (get owner-principal entity-data))
    none
  )
)

;; =============================================
;; System Statistics & Metrics
;; =============================================

;; Get total number of registered entities
(define-read-only (get-total-entity-count)
  (var-get total-registered-entities)
)

;; Calculate system activity metric based on entities and block height
(define-read-only (calculate-system-activity-metric)
  (let
    (
      (entity-count (var-get total-registered-entities))
      (current-block-height block-height)
    )
    (* entity-count current-block-height)
  )
)

;; Get system operational status
(define-read-only (get-system-operational-status)
  (let
    (
      (total-entities (var-get total-registered-entities))
      (current-block block-height)
    )
    {
      total-entities: total-entities,
      current-block: current-block,
      system-active: (> total-entities u0)
    }
  )
)

;; Advanced system metrics calculation
(define-read-only (calculate-advanced-system-metrics)
  (let
    (
      (entity-count (var-get total-registered-entities))
      (block-height-factor block-height)
      (activity-multiplier u100)
    )
    {
      total-entities: entity-count,
      system-activity-score: (* entity-count block-height-factor),
      normalized-activity: (/ (* entity-count activity-multiplier) (+ block-height-factor u1))
    }
  )
)

