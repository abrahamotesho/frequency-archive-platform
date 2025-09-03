;; Frequency-Archive-Platform
;; Implements comprehensive access control and community-driven curation mechanisms


;; System error response definitions
(define-constant INVALID-PARAMETER-LENGTH (err u304))
(define-constant UNAUTHORIZED-OPERATION (err u305)) 
(define-constant ACCESS-DENIED (err u306))
(define-constant ADMIN-PRIVILEGES-REQUIRED (err u307))
(define-constant FORBIDDEN-ACTION (err u308))
(define-constant RESOURCE-NOT-FOUND (err u301))
(define-constant RESOURCE-ALREADY-EXISTS (err u302))
(define-constant INVALID-IDENTIFIER (err u303))

;; System administrator designation
(define-constant VAULT-MASTER tx-sender)

;; Global state tracking variables
(define-data-var total-audio-assets uint u0)
(define-data-var total-collective-groups uint u0)


;; Audio asset primary registry structure
(define-map audio-asset-vault
    {asset-key: uint}
    {
        track-title: (string-ascii 64),
        artist-name: (string-ascii 32),
        ownership-principal: principal,
        duration-value: uint,
        creation-height: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access permissions control matrix
(define-map listening-permissions
    {track-reference: uint, user-address: principal}
    {permission-status: bool}
)

;; User collection management system
(define-map personal-libraries
    {library-owner: principal, library-index: uint}
    {
        library-name: (string-ascii 64),
        library-notes: (string-ascii 128),
        established-block: uint,
        last-updated-block: uint,
        total-tracks: uint,
        public-visibility: bool
    }
)

;; Collection ownership tracking
(define-map library-counter-registry
    {owner-address: principal}
    {current-library-count: uint}
)

;; Track-to-collection relationship mapping
(define-map library-track-associations
    {owner-principal: principal, lib-id: uint, track-id: uint}
    {
        inclusion-block: uint,
        ordering-position: uint
    }
)

;; Collaborative group registry
(define-map collective-group-vault
    {group-identifier: uint}
    {
        group-designation: (string-ascii 64),
        group-summary: (string-ascii 256),
        group-creator: principal,
        musical-style: (string-ascii 32),
        genesis-block: uint,
        update-block: uint,
        included-tracks: uint,
        collaboration-enabled: bool
    }
)

;; Group membership tracking
(define-map collective-membership
    {collective-key: uint, member-address: principal}
    {
        membership-active: bool,
        registration-block: uint,
        creator-privileges: bool
    }
)

;; Group content associations
(define-map collective-track-registry
    {collective-reference: uint, track-reference: uint}
    {
        adding-member: principal,
        integration-block: uint
    }
)

;; Permission grant historical records
(define-map access-grant-ledger
    {track-key: uint, granter-address: principal, grantee-address: principal}
    {
        authorization-block: uint,
        termination-block: uint,
        current-status: bool
    }
)

;; User evaluation system
(define-map track-evaluation-records
    {evaluated-track: uint, reviewer-address: principal}
    {
        rating-value: uint,
        review-text: (optional (string-ascii 256)),
        evaluation-block: uint,
        original-evaluation-block: uint
    }
)

;; Aggregated evaluation metrics
(define-map evaluation-aggregates
    {target-track: uint}
    {
        total-evaluations: uint,
        recent-evaluation-block: uint
    }
)


;; Asset existence verification helper
(define-private (verify-asset-exists (target-asset uint))
    (is-some (map-get? audio-asset-vault {asset-key: target-asset}))
)

;; Ownership verification helper
(define-private (verify-ownership-rights (target-asset uint) (claiming-user principal))
    (match (map-get? audio-asset-vault {asset-key: target-asset})
        asset-record (is-eq (get ownership-principal asset-record) claiming-user)
        false
    )
)

;; Duration extraction helper
(define-private (extract-asset-duration (target-asset uint))
    (default-to u0 
        (get duration-value 
            (map-get? audio-asset-vault {asset-key: target-asset})
        )
    )
)

;; Tag validation helper
(define-private (validate-single-tag (tag-element (string-ascii 24)))
    (and 
        (> (len tag-element) u0)
        (< (len tag-element) u25)
    )
)

;; Tag list validation helper
(define-private (validate-tag-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
    )
)

;; Library counter retrieval helper
(define-private (fetch-current-library-count (owner-addr principal))
    (get current-library-count (default-to {current-library-count: u0} 
        (map-get? library-counter-registry {owner-address: owner-addr})))
)

;; Track identifier preparation helper
(define-private (format-track-identifier (track-ref uint))
    {track-id: track-ref}
)

;; Collective track integration helper
(define-private (process-collective-track-addition (track-info {track-id: uint}))
    (let
        ((target-track (get track-id track-info)))
        (and 
            (verify-asset-exists target-track)
            (map-insert collective-track-registry
                {collective-reference: (var-get total-collective-groups), track-reference: target-track}
                {
                    adding-member: tx-sender,
                    integration-block: block-height
                }
            )
        )
    )
)


;; Primary asset registration function
(define-public (register-audio-asset 
        (track-title (string-ascii 64))
        (artist-name (string-ascii 32))
        (duration-value uint)
        (genre-classification (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-asset-id (+ (var-get total-audio-assets) u1)))

        ;; Parameter validation sequence
        (asserts! (and (> (len track-title) u0) (< (len track-title) u65)) INVALID-IDENTIFIER)
        (asserts! (and (> (len artist-name) u0) (< (len artist-name) u33)) INVALID-IDENTIFIER)
        (asserts! (and (> duration-value u0) (< duration-value u10000)) INVALID-PARAMETER-LENGTH)
        (asserts! (and (> (len genre-classification) u0) (< (len genre-classification) u33)) INVALID-IDENTIFIER)
        (asserts! (validate-tag-collection metadata-tags) INVALID-IDENTIFIER)

        ;; Registry insertion operation
        (map-insert audio-asset-vault
            {asset-key: next-asset-id}
            {
                track-title: track-title,
                artist-name: artist-name,
                ownership-principal: tx-sender,
                duration-value: duration-value,
                creation-height: block-height,
                genre-classification: genre-classification,
                metadata-tags: metadata-tags
            }
        )

        ;; Initial permission establishment
        (map-insert listening-permissions
            {track-reference: next-asset-id, user-address: tx-sender}
            {permission-status: true}
        )

        ;; Counter update and response
        (var-set total-audio-assets next-asset-id)
        (ok next-asset-id)
    )
)

;; Asset removal function
(define-public (remove-audio-asset (target-asset uint))
    (let
        ((asset-record (unwrap! (map-get? audio-asset-vault {asset-key: target-asset}) RESOURCE-NOT-FOUND)))

        ;; Existence and ownership verification
        (asserts! (verify-asset-exists target-asset) RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) UNAUTHORIZED-OPERATION)

        ;; Registry cleanup operations
        (map-delete audio-asset-vault {asset-key: target-asset})
        (map-delete listening-permissions {track-reference: target-asset, user-address: tx-sender})
        (ok true)
    )
)

;; Ownership transfer function
(define-public (transfer-asset-ownership (target-asset uint) (recipient-principal principal))
    (let
        ((asset-record (unwrap! (map-get? audio-asset-vault {asset-key: target-asset}) RESOURCE-NOT-FOUND)))

        ;; Authorization verification
        (asserts! (verify-asset-exists target-asset) RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) UNAUTHORIZED-OPERATION)

        ;; Ownership record update
        (map-set audio-asset-vault
            {asset-key: target-asset}
            (merge asset-record {ownership-principal: recipient-principal})
        )
        (ok true)
    )
)

;; Asset metadata modification function
(define-public (modify-asset-metadata 
        (target-asset uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? audio-asset-vault {asset-key: target-asset}) RESOURCE-NOT-FOUND)))

        ;; Authorization and parameter validation
        (asserts! (verify-asset-exists target-asset) RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) UNAUTHORIZED-OPERATION)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) INVALID-IDENTIFIER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) INVALID-PARAMETER-LENGTH)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) INVALID-IDENTIFIER)
        (asserts! (validate-tag-collection updated-tags) INVALID-IDENTIFIER)

        ;; Metadata update operation
        (map-set audio-asset-vault
            {asset-key: target-asset}
            (merge asset-record {
                track-title: updated-title,
                duration-value: updated-duration,
                genre-classification: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Personal library track addition function
(define-public (include-track-in-library 
        (library-index uint)
        (target-track uint)
    )
    (let
        ((library-record (unwrap! (map-get? personal-libraries {library-owner: tx-sender, library-index: library-index}) RESOURCE-NOT-FOUND))
         (track-record (unwrap! (map-get? audio-asset-vault {asset-key: target-track}) RESOURCE-NOT-FOUND))
         (user-permissions (default-to {permission-status: false} (map-get? listening-permissions {track-reference: target-track, user-address: tx-sender}))))

        ;; Access verification sequence
        (asserts! (verify-asset-exists target-track) RESOURCE-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-principal track-record) tx-sender)
                    (get permission-status user-permissions)
                  ) 
                ACCESS-DENIED)

        ;; Duplicate prevention check
        (asserts! (is-none (map-get? library-track-associations {owner-principal: tx-sender, lib-id: library-index, track-id: target-track})) 
                 RESOURCE-ALREADY-EXISTS)

        (ok true)
    )
)

;; Access permission granting function
(define-public (authorize-track-access 
        (target-track uint)
        (beneficiary-principal principal)
    )
    (let
        ((track-record (unwrap! (map-get? audio-asset-vault {asset-key: target-track}) RESOURCE-NOT-FOUND)))

        ;; Ownership and parameter validation
        (asserts! (verify-asset-exists target-track) RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal track-record) tx-sender) UNAUTHORIZED-OPERATION)
        (asserts! (not (is-eq tx-sender beneficiary-principal)) INVALID-IDENTIFIER)

        ;; Existing grant verification
        (asserts! (is-none (map-get? listening-permissions {track-reference: target-track, user-address: beneficiary-principal})) 
                 RESOURCE-ALREADY-EXISTS)

        ;; Permission record creation
        (map-insert listening-permissions
            {track-reference: target-track, user-address: beneficiary-principal}
            {permission-status: true}
        )

        ;; Historical record maintenance
        (map-insert access-grant-ledger
            {track-key: target-track, granter-address: tx-sender, grantee-address: beneficiary-principal}
            {
                authorization-block: block-height,
                termination-block: u0,
                current-status: true
            }
        )

        (ok true)
    )
)

;; Access permission revocation function
(define-public (revoke-track-access 
        (target-track uint)
        (target-beneficiary principal)
    )
    (let
        ((track-record (unwrap! (map-get? audio-asset-vault {asset-key: target-track}) RESOURCE-NOT-FOUND))
         (grant-record (unwrap! (map-get? access-grant-ledger {track-key: target-track, granter-address: tx-sender, grantee-address: target-beneficiary}) RESOURCE-NOT-FOUND)))

        ;; Authorization and status verification
        (asserts! (verify-asset-exists target-track) RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal track-record) tx-sender) UNAUTHORIZED-OPERATION)
        (asserts! (get current-status grant-record) ACCESS-DENIED)

        (ok true)
    )
)

;; User feedback submission function
(define-public (record-track-evaluation 
        (target-track uint)
        (rating-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((track-record (unwrap! (map-get? audio-asset-vault {asset-key: target-track}) RESOURCE-NOT-FOUND))
         (user-permissions (default-to {permission-status: false} (map-get? listening-permissions {track-reference: target-track, user-address: tx-sender})))
         (prior-evaluation (map-get? track-evaluation-records {evaluated-track: target-track, reviewer-address: tx-sender})))

        ;; Access and parameter validation
        (asserts! (verify-asset-exists target-track) RESOURCE-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-principal track-record) tx-sender)
                    (get permission-status user-permissions)
                  ) 
                ACCESS-DENIED)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) INVALID-IDENTIFIER)

        ;; Commentary validation when provided
        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (< (len (default-to "" review-commentary)) u257)
                      ) 
                    INVALID-IDENTIFIER)
            true
        )

        ;; Evaluation record management
        (if (is-some prior-evaluation)
            ;; Update existing evaluation
            (map-set track-evaluation-records
                {evaluated-track: target-track, reviewer-address: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    evaluation-block: block-height,
                    original-evaluation-block: (get original-evaluation-block (unwrap! prior-evaluation RESOURCE-NOT-FOUND))
                }
            )
            ;; Create new evaluation
            (map-insert track-evaluation-records
                {evaluated-track: target-track, reviewer-address: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    evaluation-block: block-height,
                    original-evaluation-block: block-height
                }
            )
        )

        ;; Aggregate statistics update
        (match (map-get? evaluation-aggregates {target-track: target-track})
            current-stats (map-set evaluation-aggregates
                {target-track: target-track}
                (merge current-stats {
                    total-evaluations: (if (is-some prior-evaluation) 
                                      (get total-evaluations current-stats) 
                                      (+ (get total-evaluations current-stats) u1)),
                    recent-evaluation-block: block-height
                })
            )
            (map-insert evaluation-aggregates
                {target-track: target-track}
                {
                    total-evaluations: u1,
                    recent-evaluation-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Collaborative group establishment function
(define-public (create-collaborative-collective
        (group-designation (string-ascii 64))
        (group-summary (string-ascii 256))
        (musical-style (string-ascii 32))
        (founding-tracks (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((new-collective-id (+ (var-get total-collective-groups) u1))
         (verified-tracks (filter verify-asset-exists founding-tracks)))

        ;; Input parameter validation
        (asserts! (and (> (len group-designation) u0) (< (len group-designation) u65)) INVALID-IDENTIFIER)
        (asserts! (and (> (len group-summary) u0) (< (len group-summary) u257)) INVALID-IDENTIFIER)
        (asserts! (and (> (len musical-style) u0) (< (len musical-style) u33)) INVALID-IDENTIFIER)

        ;; Founder membership establishment
        (map-insert collective-membership
            {collective-key: new-collective-id, member-address: tx-sender}
            {
                membership-active: true,
                registration-block: block-height,
                creator-privileges: true
            }
        )

        ;; Track integration processing
        (map process-collective-track-addition (map format-track-identifier verified-tracks))

        ;; Registry counter update
        (var-set total-collective-groups new-collective-id)

        (ok new-collective-id)
    )
)

