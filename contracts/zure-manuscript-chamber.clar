;; zure-manuscript-chamber
;; A decentralized framework for cataloging and managing digital creative expressions

;; System authority and response code definitions
(define-constant PROTOCOL-OVERSEER tx-sender)
(define-constant RESPONSE-RESOURCE-MISSING (err u301))
(define-constant RESPONSE-CONFLICTING-ENTRY (err u302))
(define-constant RESPONSE-VALIDATION-FAILURE (err u303))
(define-constant RESPONSE-PARAMETER-OVERFLOW (err u304))
(define-constant RESPONSE-AUTHENTICATION-REJECTED (err u305))
(define-constant RESPONSE-PERMISSION-INSUFFICIENT (err u306))
(define-constant RESPONSE-ELEVATED-ACCESS-REQUIRED (err u307))
(define-constant RESPONSE-OPERATION-BLOCKED (err u308))

;; Protocol state management variables
(define-data-var compilation-index uint u0)
(define-data-var resource-sequence-counter uint u0)

;; Central resource metadata repository
(define-map resource-metadata-store
    {resource-key: uint}
    {
        caption: (string-ascii 64),
        originator: (string-ascii 32),
        current-guardian: principal,
        temporal-span: uint,
        inception-height: uint,
        category-label: (string-ascii 32),
        descriptor-array: (list 8 (string-ascii 24))
    }
)

;; Authorization matrix for resource access control
(define-map access-authorization-matrix
    {resource-key: uint, authorized-entity: principal}
    {authorization-status: bool}
)

;; Curated collection metadata registry
(define-map curated-collection-registry
    {collection-key: uint}
    {
        collection-caption: (string-ascii 64),
        collection-synopsis: (string-ascii 256),
        collection-overseer: principal,
        thematic-focus: (string-ascii 32),
        formation-height: uint,
        modification-height: uint,
        contained-resources: uint,
        collaborative-mode: bool
    }
)

;; Collection participation tracking system
(define-map collection-participation-matrix
    {collection-key: uint, entity: principal}
    {
        participation-status: bool,
        enrollment-height: uint,
        overseer-privilege: bool
    }
)

;; Collection resource membership mapping
(define-map collection-resource-associations
    {collection-key: uint, resource-key: uint}
    {
        contributing-entity: principal,
        association-height: uint
    }
)

;; Individual portfolio management system
(define-map individual-portfolio-registry
    {portfolio-owner: principal, portfolio-key: uint}
    {
        portfolio-caption: (string-ascii 64),
        portfolio-summary: (string-ascii 128),
        establishment-height: uint,
        revision-height: uint,
        resource-quantity: uint,
        visibility-setting: bool
    }
)

;; Portfolio content association mapping
(define-map portfolio-content-associations
    {portfolio-owner: principal, portfolio-key: uint, resource-key: uint}
    {
        inclusion-height: uint,
        sequence-position: uint
    }
)

;; Portfolio sequence tracking for owners
(define-map owner-portfolio-sequences
    {portfolio-owner: principal}
    {subsequent-portfolio-key: uint}
)

;; Authorization transaction history ledger
(define-map authorization-transaction-ledger
    {resource-key: uint, authorization-grantor: principal, authorization-recipient: principal}
    {
        grant-height: uint,
        revocation-height: uint,
        current-validity: bool
    }
)

;; Resource evaluation system
(define-map resource-evaluation-registry
    {resource-key: uint, evaluator: principal}
    {
        evaluation-score: uint,
        evaluation-commentary: (optional (string-ascii 256)),
        recent-update-height: uint,
        initial-evaluation-height: uint
    }
)

;; Aggregated evaluation statistics
(define-map evaluation-statistics-registry
    {resource-key: uint}
    {
        total-evaluations: uint,
        most-recent-evaluation-height: uint
    }
)

;; Internal validation and utility procedures

;; Confirms resource presence in the registry
(define-private (confirm-resource-presence (resource-key uint))
    (is-some (map-get? resource-metadata-store {resource-key: resource-key}))
)

;; Extracts temporal span information for a resource
(define-private (extract-resource-duration (resource-key uint))
    (default-to u0 
        (get temporal-span 
            (map-get? resource-metadata-store {resource-key: resource-key})
        )
    )
)

;; Validates individual descriptor format compliance
(define-private (validate-descriptor-format (descriptor (string-ascii 24)))
    (and 
        (> (len descriptor) u0)
        (< (len descriptor) u25)
    )
)

;; Validates descriptor array compliance with system constraints
(define-private (validate-descriptor-collection (descriptor-array (list 8 (string-ascii 24))))
    (and
        (> (len descriptor-array) u0)
        (<= (len descriptor-array) u8)
        (is-eq (len (filter validate-descriptor-format descriptor-array)) (len descriptor-array))
    )
)

;; Verifies guardian authority for resource operations
(define-private (confirm-guardian-authority (resource-key uint) (claimed-guardian principal))
    (match (map-get? resource-metadata-store {resource-key: resource-key})
        resource-metadata (is-eq (get current-guardian resource-metadata) claimed-guardian)
        false
    )
)

;; Determines subsequent portfolio identifier for owner
(define-private (determine-subsequent-portfolio-id (portfolio-owner principal))
    (get subsequent-portfolio-key (default-to {subsequent-portfolio-key: u0} 
        (map-get? owner-portfolio-sequences {portfolio-owner: portfolio-owner})))
)

;; Public interface procedures for system interaction

;; Resource evaluation submission procedure
(define-public (submit-resource-evaluation 
        (resource-key uint)
        (evaluation-score uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-store {resource-key: resource-key}) RESPONSE-RESOURCE-MISSING))
         (authorization-record (default-to {authorization-status: false} (map-get? access-authorization-matrix {resource-key: resource-key, authorized-entity: tx-sender})))
         (previous-evaluation (map-get? resource-evaluation-registry {resource-key: resource-key, evaluator: tx-sender})))

        ;; System validation procedures
        (asserts! (confirm-resource-presence resource-key) RESPONSE-RESOURCE-MISSING)
        (asserts! (or 
                    (is-eq (get current-guardian resource-metadata) tx-sender)
                    (get authorization-status authorization-record)
                  ) 
                RESPONSE-PERMISSION-INSUFFICIENT)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) RESPONSE-VALIDATION-FAILURE)

        ;; Commentary validation when provided
        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    RESPONSE-VALIDATION-FAILURE)
            true
        )

        ;; Evaluation record management
        (if (is-some previous-evaluation)
            ;; Modify existing evaluation record
            (map-set resource-evaluation-registry
                {resource-key: resource-key, evaluator: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    recent-update-height: block-height,
                    initial-evaluation-height: (get initial-evaluation-height (unwrap! previous-evaluation RESPONSE-RESOURCE-MISSING))
                }
            )
            ;; Establish new evaluation record
            (map-insert resource-evaluation-registry
                {resource-key: resource-key, evaluator: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    recent-update-height: block-height,
                    initial-evaluation-height: block-height
                }
            )
        )

        ;; Statistical data maintenance
        (match (map-get? evaluation-statistics-registry {resource-key: resource-key})
            current-statistics (map-set evaluation-statistics-registry
                {resource-key: resource-key}
                (merge current-statistics {
                    total-evaluations: (if (is-some previous-evaluation) 
                                      (get total-evaluations current-statistics) 
                                      (+ (get total-evaluations current-statistics) u1)),
                    most-recent-evaluation-height: block-height
                })
            )
            (map-insert evaluation-statistics-registry
                {resource-key: resource-key}
                {
                    total-evaluations: u1,
                    most-recent-evaluation-height: block-height
                }
            )
        )

        (ok true)
    )
)

;; Resource registration procedure for new digital content
(define-public (establish-resource-record 
        (caption (string-ascii 64))
        (originator (string-ascii 32))
        (temporal-span uint)
        (category-label (string-ascii 32))
        (descriptor-array (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-resource-key (+ (var-get resource-sequence-counter) u1)))

        ;; Parameter validation procedures
        (asserts! (and (> (len caption) u0) (< (len caption) u65)) RESPONSE-VALIDATION-FAILURE)
        (asserts! (and (> (len originator) u0) (< (len originator) u33)) RESPONSE-VALIDATION-FAILURE)
        (asserts! (and (> temporal-span u0) (< temporal-span u10000)) RESPONSE-PARAMETER-OVERFLOW)
        (asserts! (and (> (len category-label) u0) (< (len category-label) u33)) RESPONSE-VALIDATION-FAILURE)
        (asserts! (validate-descriptor-collection descriptor-array) RESPONSE-VALIDATION-FAILURE)

        ;; Resource metadata establishment
        (map-insert resource-metadata-store
            {resource-key: fresh-resource-key}
            {
                caption: caption,
                originator: originator,
                current-guardian: tx-sender,
                temporal-span: temporal-span,
                inception-height: block-height,
                category-label: category-label,
                descriptor-array: descriptor-array
            }
        )

        ;; Initial authorization setup for originator
        (map-insert access-authorization-matrix
            {resource-key: fresh-resource-key, authorized-entity: tx-sender}
            {authorization-status: true}
        )

        ;; Counter advancement and identifier return
        (var-set resource-sequence-counter fresh-resource-key)
        (ok fresh-resource-key)
    )
)

;; Resource removal procedure from system registry
(define-public (eliminate-resource-record (resource-key uint))
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-store {resource-key: resource-key}) RESPONSE-RESOURCE-MISSING)))

        ;; Authority validation procedures
        (asserts! (confirm-resource-presence resource-key) RESPONSE-RESOURCE-MISSING)
        (asserts! (is-eq (get current-guardian resource-metadata) tx-sender) RESPONSE-AUTHENTICATION-REJECTED)

        ;; Resource record elimination
        (map-delete resource-metadata-store {resource-key: resource-key})
        (map-delete access-authorization-matrix {resource-key: resource-key, authorized-entity: tx-sender})
        (ok true)
    )
)

;; Guardian authority transfer procedure
(define-public (transfer-guardian-authority (resource-key uint) (successor-guardian principal))
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-store {resource-key: resource-key}) RESPONSE-RESOURCE-MISSING)))

        ;; Authority validation procedures
        (asserts! (confirm-resource-presence resource-key) RESPONSE-RESOURCE-MISSING)
        (asserts! (is-eq (get current-guardian resource-metadata) tx-sender) RESPONSE-AUTHENTICATION-REJECTED)

        ;; Guardian record modification
        (map-set resource-metadata-store
            {resource-key: resource-key}
            (merge resource-metadata {current-guardian: successor-guardian})
        )
        (ok true)
    )
)

;; Resource metadata modification procedure
(define-public (modify-resource-metadata 
        (resource-key uint) 
        (updated-caption (string-ascii 64)) 
        (updated-temporal-span uint) 
        (updated-category-label (string-ascii 32)) 
        (updated-descriptor-array (list 8 (string-ascii 24)))
    )
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-store {resource-key: resource-key}) RESPONSE-RESOURCE-MISSING)))

        ;; Authority and parameter validation
        (asserts! (confirm-resource-presence resource-key) RESPONSE-RESOURCE-MISSING)
        (asserts! (is-eq (get current-guardian resource-metadata) tx-sender) RESPONSE-AUTHENTICATION-REJECTED)
        (asserts! (and (> (len updated-caption) u0) (< (len updated-caption) u65)) RESPONSE-VALIDATION-FAILURE)
        (asserts! (and (> updated-temporal-span u0) (< updated-temporal-span u10000)) RESPONSE-PARAMETER-OVERFLOW)
        (asserts! (and (> (len updated-category-label) u0) (< (len updated-category-label) u33)) RESPONSE-VALIDATION-FAILURE)
        (asserts! (validate-descriptor-collection updated-descriptor-array) RESPONSE-VALIDATION-FAILURE)

        ;; Metadata record modification
        (map-set resource-metadata-store
            {resource-key: resource-key}
            (merge resource-metadata {
                caption: updated-caption,
                temporal-span: updated-temporal-span,
                category-label: updated-category-label,
                descriptor-array: updated-descriptor-array
            })
        )
        (ok true)
    )
)

;; Individual portfolio content addition procedure
(define-public (incorporate-portfolio-content 
        (portfolio-key uint)
        (resource-key uint)
    )
    (let
        ((portfolio-metadata (unwrap! (map-get? individual-portfolio-registry {portfolio-owner: tx-sender, portfolio-key: portfolio-key}) RESPONSE-RESOURCE-MISSING))
         (resource-metadata (unwrap! (map-get? resource-metadata-store {resource-key: resource-key}) RESPONSE-RESOURCE-MISSING))
         (authorization-record (default-to {authorization-status: false} (map-get? access-authorization-matrix {resource-key: resource-key, authorized-entity: tx-sender}))))

        ;; System validation procedures
        (asserts! (confirm-resource-presence resource-key) RESPONSE-RESOURCE-MISSING)
        (asserts! (or 
                    (is-eq (get current-guardian resource-metadata) tx-sender)
                    (get authorization-status authorization-record)
                  ) 
                RESPONSE-PERMISSION-INSUFFICIENT)

        ;; Duplication prevention mechanism
        (asserts! (is-none (map-get? portfolio-content-associations {portfolio-owner: tx-sender, portfolio-key: portfolio-key, resource-key: resource-key})) 
                 RESPONSE-CONFLICTING-ENTRY)

        (ok true)
    )
)

;; Resource access authorization granting procedure
(define-public (establish-resource-authorization 
        (resource-key uint)
        (recipient-entity principal)
    )
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-store {resource-key: resource-key}) RESPONSE-RESOURCE-MISSING)))

        ;; Authority validation procedures
        (asserts! (confirm-resource-presence resource-key) RESPONSE-RESOURCE-MISSING)
        (asserts! (is-eq (get current-guardian resource-metadata) tx-sender) RESPONSE-AUTHENTICATION-REJECTED)
        (asserts! (not (is-eq tx-sender recipient-entity)) RESPONSE-VALIDATION-FAILURE)

        ;; Existing authorization prevention
        (asserts! (is-none (map-get? access-authorization-matrix {resource-key: resource-key, authorized-entity: recipient-entity})) 
                 RESPONSE-CONFLICTING-ENTRY)

        ;; Authorization record establishment
        (map-insert access-authorization-matrix
            {resource-key: resource-key, authorized-entity: recipient-entity}
            {authorization-status: true}
        )

        ;; Transaction history documentation
        (map-insert authorization-transaction-ledger
            {resource-key: resource-key, authorization-grantor: tx-sender, authorization-recipient: recipient-entity}
            {
                grant-height: block-height,
                revocation-height: u0,
                current-validity: true
            }
        )

        (ok true)
    )
)

;; Resource access authorization revocation procedure
(define-public (terminate-resource-authorization 
        (resource-key uint)
        (target-entity principal)
    )
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-store {resource-key: resource-key}) RESPONSE-RESOURCE-MISSING))
         (authorization-record (unwrap! (map-get? authorization-transaction-ledger {resource-key: resource-key, authorization-grantor: tx-sender, authorization-recipient: target-entity}) RESPONSE-RESOURCE-MISSING)))

        ;; Authority validation procedures
        (asserts! (confirm-resource-presence resource-key) RESPONSE-RESOURCE-MISSING)
        (asserts! (is-eq (get current-guardian resource-metadata) tx-sender) RESPONSE-AUTHENTICATION-REJECTED)
        (asserts! (get current-validity authorization-record) RESPONSE-PERMISSION-INSUFFICIENT)

        (ok true)
    )
)

