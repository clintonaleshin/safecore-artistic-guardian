;; SafeCore - Artistic asset guardian protocol

;; System configuration constants and error definitions
(define-constant SYSTEM_AUTHORITY tx-sender)
(define-constant ERROR_UNAUTHORIZED_ACCESS (err u401))
(define-constant ERROR_INVALID_RESOURCE (err u404))
(define-constant ERROR_RESOURCE_EXISTS (err u409))
(define-constant ERROR_PARAMETER_VIOLATION (err u422))
(define-constant ERROR_CREDENTIAL_FAILURE (err u403))
(define-constant ERROR_ADMIN_REQUIRED (err u405))
(define-constant ERROR_OPERATION_FORBIDDEN (err u406))
(define-constant ERROR_SIZE_LIMIT_EXCEEDED (err u413))

;; Global system counters for resource tracking
(define-data-var total-registered-items uint u0)
(define-data-var total-exhibition-spaces uint u0)

;; Core registry for digital creative items
(define-map creative-item-registry
    {item-identifier: uint}
    {
        item-name: (string-ascii 64),
        artist-name: (string-ascii 32),
        rights-holder: principal,
        content-duration: uint,
        creation-block: uint,
        category-type: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Exhibition space definitions and metadata
(define-map exhibition-space-registry
    {exhibition-identifier: uint}
    {
        space-title: (string-ascii 64),
        space-description: (string-ascii 256),
        space-creator: principal,
        thematic-focus: (string-ascii 32),
        established-block: uint,
        last-modified-block: uint,
        total-items: uint,
        community-access: bool
    }
)

;; Membership tracking for exhibition spaces
(define-map exhibition-membership
    {exhibition-identifier: uint, member-address: principal}
    {
        membership-status: bool,
        joined-at-block: uint,
        is-founder: bool
    }
)

;; Item placement within exhibition spaces
(define-map exhibition-item-mapping
    {exhibition-identifier: uint, item-identifier: uint}
    {
        contributor-address: principal,
        placement-block: uint
    }
)

;; Personal collection management system
(define-map personal-collection-registry
    {collector: principal, collection-identifier: uint}
    {
        collection-name: (string-ascii 64),
        collection-notes: (string-ascii 128),
        inception-block: uint,
        update-block: uint,
        item-quantity: uint,
        visibility-public: bool
    }
)

;; Collection item associations
(define-map collection-item-associations
    {collector: principal, collection-identifier: uint, item-identifier: uint}
    {
        addition-timestamp: uint,
        display-position: uint
    }
)

;; User collection tracking counters
(define-map collector-tracking
    {collector: principal}
    {latest-collection-identifier: uint}
)

;; Access control and permissions matrix
(define-map item-access-matrix
    {item-identifier: uint, authorized-user: principal}
    {permission-granted: bool}
)

;; Historical permission tracking
(define-map permission-audit-trail
    {item-identifier: uint, grantor-address: principal, recipient-address: principal}
    {
        authorization-block: uint,
        revocation-block: uint,
        current-status: bool
    }
)

;; User evaluation and feedback system
(define-map user-feedback-registry
    {item-identifier: uint, evaluator: principal}
    {
        evaluation-score: uint,
        feedback-text: (optional (string-ascii 256)),
        last-update-block: uint,
        initial-evaluation-block: uint
    }
)

;; Aggregated evaluation metrics
(define-map evaluation-statistics
    {item-identifier: uint}
    {
        evaluation-count: uint,
        most-recent-evaluation: uint
    }
)

;; Internal validation functions for system integrity
(define-private (validate-item-exists (item-id uint))
    (is-some (map-get? creative-item-registry {item-identifier: item-id}))
)

(define-private (confirm-ownership-rights (item-id uint) (claimant principal))
    (match (map-get? creative-item-registry {item-identifier: item-id})
        item-record (is-eq (get rights-holder item-record) claimant)
        false
    )
)

(define-private (extract-item-duration (item-id uint))
    (default-to u0 
        (get content-duration 
            (map-get? creative-item-registry {item-identifier: item-id})
        )
    )
)

(define-private (validate-metadata-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (< (len tag) u25)
    )
)

(define-private (validate-tag-collection (tags (list 8 (string-ascii 24))))
    (and
        (> (len tags) u0)
        (<= (len tags) u8)
        (is-eq (len (filter validate-metadata-tag tags)) (len tags))
    )
)

(define-private (retrieve-latest-collection-id (user principal))
    (get latest-collection-identifier (default-to {latest-collection-identifier: u0} 
        (map-get? collector-tracking {collector: user})))
)

(define-private (format-item-for-batch (item-id uint))
    {item-identifier: item-id}
)

(define-private (process-exhibition-addition (item-data {item-identifier: uint}))
    (let
        ((target-item (get item-identifier item-data)))
        (and 
            (validate-item-exists target-item)
            (map-insert exhibition-item-mapping
                {exhibition-identifier: (var-get total-exhibition-spaces), item-identifier: target-item}
                {
                    contributor-address: tx-sender,
                    placement-block: block-height
                }
            )
        )
    )
)

;; Public interface for access permission management
(define-public (authorize-item-access 
        (target-item uint)
        (beneficiary principal)
    )
    (let
        ((item-record (unwrap! (map-get? creative-item-registry {item-identifier: target-item}) ERROR_INVALID_RESOURCE)))

        (asserts! (validate-item-exists target-item) ERROR_INVALID_RESOURCE)
        (asserts! (is-eq (get rights-holder item-record) tx-sender) ERROR_CREDENTIAL_FAILURE)
        (asserts! (not (is-eq tx-sender beneficiary)) ERROR_PARAMETER_VIOLATION)
        (asserts! (is-none (map-get? item-access-matrix {item-identifier: target-item, authorized-user: beneficiary})) 
                 ERROR_RESOURCE_EXISTS)

        (map-insert item-access-matrix
            {item-identifier: target-item, authorized-user: beneficiary}
            {permission-granted: true}
        )

        (map-insert permission-audit-trail
            {item-identifier: target-item, grantor-address: tx-sender, recipient-address: beneficiary}
            {
                authorization-block: block-height,
                revocation-block: u0,
                current-status: true
            }
        )

        (ok true)
    )
)

;; Public interface for user evaluation submission
(define-public (register-user-evaluation 
        (target-item uint)
        (quality-score uint)
        (commentary (optional (string-ascii 256)))
    )
    (let
        ((item-record (unwrap! (map-get? creative-item-registry {item-identifier: target-item}) ERROR_INVALID_RESOURCE))
         (access-status (default-to {permission-granted: false} (map-get? item-access-matrix {item-identifier: target-item, authorized-user: tx-sender})))
         (prior-evaluation (map-get? user-feedback-registry {item-identifier: target-item, evaluator: tx-sender})))

        (asserts! (validate-item-exists target-item) ERROR_INVALID_RESOURCE)
        (asserts! (or 
                    (is-eq (get rights-holder item-record) tx-sender)
                    (get permission-granted access-status)
                  ) 
                ERROR_UNAUTHORIZED_ACCESS)
        (asserts! (and (>= quality-score u1) (<= quality-score u5)) ERROR_PARAMETER_VIOLATION)

        (if (is-some commentary)
            (asserts! (and 
                        (> (len (default-to "" commentary)) u0) 
                        (< (len (default-to "" commentary)) u257)
                      ) 
                    ERROR_PARAMETER_VIOLATION)
            true
        )

        (if (is-some prior-evaluation)
            (map-set user-feedback-registry
                {item-identifier: target-item, evaluator: tx-sender}
                {
                    evaluation-score: quality-score,
                    feedback-text: commentary,
                    last-update-block: block-height,
                    initial-evaluation-block: (get initial-evaluation-block (unwrap! prior-evaluation ERROR_INVALID_RESOURCE))
                }
            )
            (map-insert user-feedback-registry
                {item-identifier: target-item, evaluator: tx-sender}
                {
                    evaluation-score: quality-score,
                    feedback-text: commentary,
                    last-update-block: block-height,
                    initial-evaluation-block: block-height
                }
            )
        )

        (match (map-get? evaluation-statistics {item-identifier: target-item})
            current-stats (map-set evaluation-statistics
                {item-identifier: target-item}
                (merge current-stats {
                    evaluation-count: (if (is-some prior-evaluation) 
                                      (get evaluation-count current-stats) 
                                      (+ (get evaluation-count current-stats) u1)),
                    most-recent-evaluation: block-height
                })
            )
            (map-insert evaluation-statistics
                {item-identifier: target-item}
                {
                    evaluation-count: u1,
                    most-recent-evaluation: block-height
                }
            )
        )

        (ok true)
    )
)

;; Public interface for personal collection creation
;; Public interface for adding items to personal collections
(define-public (include-item-in-collection 
        (collection-id uint)
        (target-item uint)
        (position-order uint)
    )
    (let
        ((collection-record (unwrap! (map-get? personal-collection-registry {collector: tx-sender, collection-identifier: collection-id}) ERROR_INVALID_RESOURCE))
         (item-record (unwrap! (map-get? creative-item-registry {item-identifier: target-item}) ERROR_INVALID_RESOURCE))
         (access-status (default-to {permission-granted: false} (map-get? item-access-matrix {item-identifier: target-item, authorized-user: tx-sender}))))

        (asserts! (validate-item-exists target-item) ERROR_INVALID_RESOURCE)
        (asserts! (or 
                    (is-eq (get rights-holder item-record) tx-sender)
                    (get permission-granted access-status)
                  ) 
                ERROR_UNAUTHORIZED_ACCESS)
        (asserts! (is-none (map-get? collection-item-associations {collector: tx-sender, collection-identifier: collection-id, item-identifier: target-item})) 
                ERROR_RESOURCE_EXISTS)

        (ok true)
    )
)

;; Public interface for digital item registration
(define-public (register-creative-item 
        (item-title (string-ascii 64))
        (creator-identity (string-ascii 32))
        (content-length uint)
        (genre-classification (string-ascii 32))
        (descriptive-tags (list 8 (string-ascii 24)))
    )
    (let
        ((new-item-id (+ (var-get total-registered-items) u1)))

        (asserts! (and 
                    (> (len item-title) u0) 
                    (<= (len item-title) u64)
                  ) 
                ERROR_PARAMETER_VIOLATION)
        (asserts! (and 
                    (> (len creator-identity) u0) 
                    (<= (len creator-identity) u32)
                  ) 
                ERROR_PARAMETER_VIOLATION)
        (asserts! (> content-length u0) ERROR_PARAMETER_VIOLATION)
        (asserts! (and 
                    (> (len genre-classification) u0) 
                    (<= (len genre-classification) u32)
                  ) 
                ERROR_PARAMETER_VIOLATION)
        (asserts! (validate-tag-collection descriptive-tags) ERROR_PARAMETER_VIOLATION)

        (map-insert creative-item-registry
            {item-identifier: new-item-id}
            {
                item-name: item-title,
                artist-name: creator-identity,
                rights-holder: tx-sender,
                content-duration: content-length,
                creation-block: block-height,
                category-type: genre-classification,
                metadata-tags: descriptive-tags
            }
        )

        (var-set total-registered-items new-item-id)

        (ok new-item-id)
    )
)

;; Read-only function for item access verification
(define-read-only (verify-item-access (item-id uint) (user-address principal))
    (let
        ((item-record (map-get? creative-item-registry {item-identifier: item-id}))
         (access-record (map-get? item-access-matrix {item-identifier: item-id, authorized-user: user-address})))

        (if (is-some item-record)
            (or 
                (is-eq (get rights-holder (unwrap-panic item-record)) user-address)
                (default-to false (get permission-granted access-record))
            )
            false
        )
    )
)

;; Read-only function for retrieving item metadata
(define-read-only (fetch-item-details (item-id uint))
    (map-get? creative-item-registry {item-identifier: item-id})
)

;; Read-only function for collection information retrieval
(define-read-only (get-collection-info (collector principal) (collection-id uint))
    (map-get? personal-collection-registry {collector: collector, collection-identifier: collection-id})
)

;; Read-only function for exhibition space details
(define-read-only (fetch-exhibition-details (exhibition-id uint))
    (map-get? exhibition-space-registry {exhibition-identifier: exhibition-id})
)

;; Read-only function for evaluation statistics
(define-read-only (get-item-evaluation-stats (item-id uint))
    (map-get? evaluation-statistics {item-identifier: item-id})
)

