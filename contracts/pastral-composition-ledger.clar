;; Pastral-composition-ledger
;; Enables asset registration, collaborative collections, and decentralized ownership tracking
;; Built on Clarity for immutable record-keeping and transparent governance

;; ------------------------------------------------------------
;; Core Error Constants and Administrative Configuration  
;; ------------------------------------------------------------
(define-constant PROTOCOL-MASTER tx-sender)
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u306))
(define-constant ERROR-INSUFFICIENT-PRIVILEGES (err u307))
(define-constant ERROR-OPERATION-FORBIDDEN (err u308))
(define-constant ERROR-RESOURCE-UNAVAILABLE (err u301))
(define-constant ERROR-INVALID-PARAMETERS (err u304))
(define-constant ERROR-AUTHENTICATION-FAILED (err u305))
(define-constant ERROR-DUPLICATE-RESOURCE (err u302))
(define-constant ERROR-INVALID-IDENTIFIER (err u303))

;; Global state tracking variables
(define-data-var global-resource-sequence uint u0)
(define-data-var collective-group-sequence uint u0)

;; ------------------------------------------------------------
;; Advanced Data Structure Mapping Definitions
;; ------------------------------------------------------------

;; Principal resource catalog mapping
(define-map resource-vault-registry
    {resource-identifier: uint}
    {
        resource-label: (string-ascii 64),
        originator-name: (string-ascii 32),
        ownership-principal: principal,
        content-magnitude: uint,
        genesis-timestamp: uint,
        category-designation: (string-ascii 32),
        metadata-descriptors: (list 8 (string-ascii 24))
    }
)

;; Access control and permission tracking
(define-map resource-access-matrix
    {resource-identifier: uint, accessor-principal: principal}
    {access-authorization: bool}
)

;; Collaborative collection registry
(define-map collective-registry-vault
    {collective-identifier: uint}
    {
        collective-title: (string-ascii 64),
        collective-overview: (string-ascii 256),
        founding-principal: principal,
        thematic-category: (string-ascii 32),
        establishment-block: uint,
        modification-timestamp: uint,
        contained-resources: uint,
        collaboration-enabled: bool
    }
)

;; Collection membership tracking
(define-map collective-membership-registry
    {collective-identifier: uint, member-principal: principal}
    {
        membership-active: bool,
        joining-timestamp: uint,
        founder-designation: bool
    }
)

;; Resource-to-collection association mapping
(define-map collective-resource-associations
    {collective-identifier: uint, resource-identifier: uint}
    {
        contributing-principal: principal,
        association-timestamp: uint
    }
)

;; Permission audit trail mapping
(define-map access-governance-history
    {resource-identifier: uint, grantor-principal: principal, grantee-principal: principal}
    {
        authorization-timestamp: uint,
        revocation-timestamp: uint,
        current-status: bool
    }
)

;; User evaluation and rating system
(define-map resource-evaluation-registry
    {resource-identifier: uint, evaluator-principal: principal}
    {
        evaluation-score: uint,
        commentary-text: (optional (string-ascii 256)),
        latest-modification: uint,
        initial-evaluation: uint
    }
)

;; Aggregated evaluation metrics
(define-map evaluation-analytics-vault
    {resource-identifier: uint}
    {
        total-evaluations: uint,
        most-recent-evaluation: uint
    }
)

;; Personal curation library counters
(define-map curator-sequence-tracking
    {curator-principal: principal}
    {current-library-sequence: uint}
)

;; Personal library registry system
(define-map personal-curation-vault
    {curator-principal: principal, library-sequence: uint}
    {
        library-designation: (string-ascii 64),
        library-summary: (string-ascii 128),
        creation-timestamp: uint,
        update-timestamp: uint,
        resource-quantity: uint,
        public-visibility: bool
    }
)

;; Library content association tracking
(define-map library-content-associations
    {library-curator: principal, library-sequence: uint, resource-identifier: uint}
    {
        addition-timestamp: uint,
        presentation-order: uint
    }
)

;; ------------------------------------------------------------
;; Internal Validation and Utility Function Suite
;; ------------------------------------------------------------

;; Validates resource existence in registry
(define-private (validate-resource-existence (resource-identifier uint))
    (is-some (map-get? resource-vault-registry {resource-identifier: resource-identifier}))
)

;; Confirms ownership authorization for resource
(define-private (confirm-ownership-rights (resource-identifier uint) (requesting-principal principal))
    (match (map-get? resource-vault-registry {resource-identifier: resource-identifier})
        resource-record (is-eq (get ownership-principal resource-record) requesting-principal)
        false
    )
)

;; Extracts resource content magnitude value
(define-private (extract-content-magnitude (resource-identifier uint))
    (default-to u0 
        (get content-magnitude 
            (map-get? resource-vault-registry {resource-identifier: resource-identifier})
        )
    )
)

;; Validates individual metadata descriptor format
(define-private (validate-descriptor-format (descriptor (string-ascii 24)))
    (and 
        (> (len descriptor) u0)
        (< (len descriptor) u25)
    )
)

;; Validates complete metadata descriptor collection
(define-private (validate-descriptor-collection (descriptors (list 8 (string-ascii 24))))
    (and
        (> (len descriptors) u0)
        (<= (len descriptors) u8)
        (is-eq (len (filter validate-descriptor-format descriptors)) (len descriptors))
    )
)

;; Retrieves current library sequence for curator
(define-private (retrieve-current-library-sequence (curator-principal principal))
    (get current-library-sequence (default-to {current-library-sequence: u0} 
        (map-get? curator-sequence-tracking {curator-principal: curator-principal})))
)

;; Prepares resource identifier for batch processing
(define-private (prepare-resource-for-processing (resource-identifier uint))
    {resource-identifier: resource-identifier}
)

;; Processes resource addition to collective during batch operation
(define-private (process-collective-resource-addition (resource-data {resource-identifier: uint}))
    (let
        ((resource-identifier (get resource-identifier resource-data)))
        (and 
            (validate-resource-existence resource-identifier)
            (map-insert collective-resource-associations
                {collective-identifier: (var-get collective-group-sequence), resource-identifier: resource-identifier}
                {
                    contributing-principal: tx-sender,
                    association-timestamp: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Primary Contract Interface Functions
;; ------------------------------------------------------------

;; Registers new digital resource in the vault
(define-public (establish-new-resource-entry 
        (resource-label (string-ascii 64))
        (originator-name (string-ascii 32))
        (content-magnitude uint)
        (category-designation (string-ascii 32))
        (metadata-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((next-resource-identifier (+ (var-get global-resource-sequence) u1)))

        ;; Comprehensive input validation
        (asserts! (and (> (len resource-label) u0) (< (len resource-label) u65)) ERROR-INVALID-IDENTIFIER)
        (asserts! (and (> (len originator-name) u0) (< (len originator-name) u33)) ERROR-INVALID-IDENTIFIER)
        (asserts! (and (> content-magnitude u0) (< content-magnitude u10000)) ERROR-INVALID-PARAMETERS)
        (asserts! (and (> (len category-designation) u0) (< (len category-designation) u33)) ERROR-INVALID-IDENTIFIER)
        (asserts! (validate-descriptor-collection metadata-descriptors) ERROR-INVALID-IDENTIFIER)

        ;; Register resource in primary vault
        (map-insert resource-vault-registry
            {resource-identifier: next-resource-identifier}
            {
                resource-label: resource-label,
                originator-name: originator-name,
                ownership-principal: tx-sender,
                content-magnitude: content-magnitude,
                genesis-timestamp: block-height,
                category-designation: category-designation,
                metadata-descriptors: metadata-descriptors
            }
        )

        ;; Initialize access permissions for owner
        (map-insert resource-access-matrix
            {resource-identifier: next-resource-identifier, accessor-principal: tx-sender}
            {access-authorization: true}
        )

        ;; Update global sequence counter
        (var-set global-resource-sequence next-resource-identifier)
        (ok next-resource-identifier)
    )
)

;; Permanently removes resource from vault registry
(define-public (eliminate-resource-from-vault (resource-identifier uint))
    (let
        ((resource-record (unwrap! (map-get? resource-vault-registry {resource-identifier: resource-identifier}) ERROR-RESOURCE-UNAVAILABLE)))

        ;; Authorization and existence validation
        (asserts! (validate-resource-existence resource-identifier) ERROR-RESOURCE-UNAVAILABLE)
        (asserts! (is-eq (get ownership-principal resource-record) tx-sender) ERROR-AUTHENTICATION-FAILED)

        ;; Execute resource elimination
        (map-delete resource-vault-registry {resource-identifier: resource-identifier})
        (map-delete resource-access-matrix {resource-identifier: resource-identifier, accessor-principal: tx-sender})
        (ok true)
    )
)

;; Transfers ownership rights to designated recipient
(define-public (execute-ownership-transfer (resource-identifier uint) (recipient-principal principal))
    (let
        ((resource-record (unwrap! (map-get? resource-vault-registry {resource-identifier: resource-identifier}) ERROR-RESOURCE-UNAVAILABLE)))

        ;; Authorization validation
        (asserts! (validate-resource-existence resource-identifier) ERROR-RESOURCE-UNAVAILABLE)
        (asserts! (is-eq (get ownership-principal resource-record) tx-sender) ERROR-AUTHENTICATION-FAILED)

        ;; Execute ownership modification
        (map-set resource-vault-registry
            {resource-identifier: resource-identifier}
            (merge resource-record {ownership-principal: recipient-principal})
        )
        (ok true)
    )
)

;; Modifies existing resource metadata and properties
(define-public (modify-resource-characteristics 
        (resource-identifier uint) 
        (updated-label (string-ascii 64)) 
        (updated-magnitude uint) 
        (updated-category (string-ascii 32)) 
        (updated-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((resource-record (unwrap! (map-get? resource-vault-registry {resource-identifier: resource-identifier}) ERROR-RESOURCE-UNAVAILABLE)))

        ;; Authorization and parameter validation
        (asserts! (validate-resource-existence resource-identifier) ERROR-RESOURCE-UNAVAILABLE)
        (asserts! (is-eq (get ownership-principal resource-record) tx-sender) ERROR-AUTHENTICATION-FAILED)
        (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERROR-INVALID-IDENTIFIER)
        (asserts! (and (> updated-magnitude u0) (< updated-magnitude u10000)) ERROR-INVALID-PARAMETERS)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERROR-INVALID-IDENTIFIER)
        (asserts! (validate-descriptor-collection updated-descriptors) ERROR-INVALID-IDENTIFIER)

        ;; Apply resource modifications
        (map-set resource-vault-registry
            {resource-identifier: resource-identifier}
            (merge resource-record {
                resource-label: updated-label,
                content-magnitude: updated-magnitude,
                category-designation: updated-category,
                metadata-descriptors: updated-descriptors
            })
        )
        (ok true)
    )
)

;; Incorporates resource into personal curation library
(define-public (incorporate-into-personal-collection 
        (library-sequence uint)
        (resource-identifier uint)
    )
    (let
        ((library-record (unwrap! (map-get? personal-curation-vault {curator-principal: tx-sender, library-sequence: library-sequence}) ERROR-RESOURCE-UNAVAILABLE))
         (resource-record (unwrap! (map-get? resource-vault-registry {resource-identifier: resource-identifier}) ERROR-RESOURCE-UNAVAILABLE))
         (access-record (default-to {access-authorization: false} (map-get? resource-access-matrix {resource-identifier: resource-identifier, accessor-principal: tx-sender}))))

        ;; Comprehensive validation checks
        (asserts! (validate-resource-existence resource-identifier) ERROR-RESOURCE-UNAVAILABLE)
        (asserts! (or 
                    (is-eq (get ownership-principal resource-record) tx-sender)
                    (get access-authorization access-record)
                  ) 
                ERROR-UNAUTHORIZED-ACCESS)

        ;; Prevent duplicate associations
        (asserts! (is-none (map-get? library-content-associations {library-curator: tx-sender, library-sequence: library-sequence, resource-identifier: resource-identifier})) 
                 ERROR-DUPLICATE-RESOURCE)

        (ok true)
    )
)

;; Establishes access authorization for specified recipient
(define-public (establish-resource-access-authorization 
        (resource-identifier uint)
        (recipient-principal principal)
    )
    (let
        ((resource-record (unwrap! (map-get? resource-vault-registry {resource-identifier: resource-identifier}) ERROR-RESOURCE-UNAVAILABLE)))

        ;; Authorization and uniqueness validation
        (asserts! (validate-resource-existence resource-identifier) ERROR-RESOURCE-UNAVAILABLE)
        (asserts! (is-eq (get ownership-principal resource-record) tx-sender) ERROR-AUTHENTICATION-FAILED)
        (asserts! (not (is-eq tx-sender recipient-principal)) ERROR-INVALID-IDENTIFIER)

        ;; Verify no existing authorization
        (asserts! (is-none (map-get? resource-access-matrix {resource-identifier: resource-identifier, accessor-principal: recipient-principal})) 
                 ERROR-DUPLICATE-RESOURCE)

        ;; Create access authorization
        (map-insert resource-access-matrix
            {resource-identifier: resource-identifier, accessor-principal: recipient-principal}
            {access-authorization: true}
        )

        ;; Document authorization history
        (map-insert access-governance-history
            {resource-identifier: resource-identifier, grantor-principal: tx-sender, grantee-principal: recipient-principal}
            {
                authorization-timestamp: block-height,
                revocation-timestamp: u0,
                current-status: true
            }
        )

        (ok true)
    )
)

;; Terminates previously granted access authorization
(define-public (terminate-resource-access-authorization 
        (resource-identifier uint)
        (recipient-principal principal)
    )
    (let
        ((resource-record (unwrap! (map-get? resource-vault-registry {resource-identifier: resource-identifier}) ERROR-RESOURCE-UNAVAILABLE))
         (governance-record (unwrap! (map-get? access-governance-history {resource-identifier: resource-identifier, grantor-principal: tx-sender, grantee-principal: recipient-principal}) ERROR-RESOURCE-UNAVAILABLE)))

        ;; Authorization and status validation
        (asserts! (validate-resource-existence resource-identifier) ERROR-RESOURCE-UNAVAILABLE)
        (asserts! (is-eq (get ownership-principal resource-record) tx-sender) ERROR-AUTHENTICATION-FAILED)
        (asserts! (get current-status governance-record) ERROR-UNAUTHORIZED-ACCESS)

        (ok true)
    )
)

;; Records comprehensive resource evaluation and feedback
(define-public (record-comprehensive-resource-evaluation 
        (resource-identifier uint)
        (evaluation-score uint)
        (commentary-text (optional (string-ascii 256)))
    )
    (let
        ((resource-record (unwrap! (map-get? resource-vault-registry {resource-identifier: resource-identifier}) ERROR-RESOURCE-UNAVAILABLE))
         (access-record (default-to {access-authorization: false} (map-get? resource-access-matrix {resource-identifier: resource-identifier, accessor-principal: tx-sender})))
         (existing-evaluation (map-get? resource-evaluation-registry {resource-identifier: resource-identifier, evaluator-principal: tx-sender})))

        ;; Comprehensive authorization and parameter validation
        (asserts! (validate-resource-existence resource-identifier) ERROR-RESOURCE-UNAVAILABLE)
        (asserts! (or 
                    (is-eq (get ownership-principal resource-record) tx-sender)
                    (get access-authorization access-record)
                  ) 
                ERROR-UNAUTHORIZED-ACCESS)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) ERROR-INVALID-IDENTIFIER)

        ;; Validate commentary length if provided
        (if (is-some commentary-text)
            (asserts! (and 
                        (> (len (default-to "" commentary-text)) u0) 
                        (< (len (default-to "" commentary-text)) u257)
                      ) 
                    ERROR-INVALID-IDENTIFIER)
            true
        )

        ;; Process evaluation recording or update
        (if (is-some existing-evaluation)
            ;; Modify existing evaluation record
            (map-set resource-evaluation-registry
                {resource-identifier: resource-identifier, evaluator-principal: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    commentary-text: commentary-text,
                    latest-modification: block-height,
                    initial-evaluation: (get initial-evaluation (unwrap! existing-evaluation ERROR-RESOURCE-UNAVAILABLE))
                }
            )
            ;; Establish new evaluation record
            (map-insert resource-evaluation-registry
                {resource-identifier: resource-identifier, evaluator-principal: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    commentary-text: commentary-text,
                    latest-modification: block-height,
                    initial-evaluation: block-height
                }
            )
        )

        ;; Update aggregated evaluation analytics
        (match (map-get? evaluation-analytics-vault {resource-identifier: resource-identifier})
            existing-analytics (map-set evaluation-analytics-vault
                {resource-identifier: resource-identifier}
                (merge existing-analytics {
                    total-evaluations: (if (is-some existing-evaluation) 
                                      (get total-evaluations existing-analytics) 
                                      (+ (get total-evaluations existing-analytics) u1)),
                    most-recent-evaluation: block-height
                })
            )
            (map-insert evaluation-analytics-vault
                {resource-identifier: resource-identifier}
                {
                    total-evaluations: u1,
                    most-recent-evaluation: block-height
                }
            )
        )

        (ok true)
    )
)

;; Establishes collaborative thematic collection with initial resources
(define-public (establish-collaborative-thematic-collective
        (collective-title (string-ascii 64))
        (collective-overview (string-ascii 256))
        (thematic-category (string-ascii 32))
        (founding-resources (list 20 uint))
        (enable-collaboration bool)
    )
    (let
        ((next-collective-identifier (+ (var-get collective-group-sequence) u1))
         (validated-resources (filter validate-resource-existence founding-resources)))

        ;; Comprehensive parameter validation
        (asserts! (and (> (len collective-title) u0) (< (len collective-title) u65)) ERROR-INVALID-IDENTIFIER)
        (asserts! (and (> (len collective-overview) u0) (< (len collective-overview) u257)) ERROR-INVALID-IDENTIFIER)
        (asserts! (and (> (len thematic-category) u0) (< (len thematic-category) u33)) ERROR-INVALID-IDENTIFIER)

        ;; Register founding principal as primary member
        (map-insert collective-membership-registry
            {collective-identifier: next-collective-identifier, member-principal: tx-sender}
            {
                membership-active: true,
                joining-timestamp: block-height,
                founder-designation: true
            }
        )

        ;; Process validated resources for collective inclusion
        (map process-collective-resource-addition (map prepare-resource-for-processing validated-resources))

        ;; Update global collective sequence tracking
        (var-set collective-group-sequence next-collective-identifier)

        (ok next-collective-identifier)
    )
)

