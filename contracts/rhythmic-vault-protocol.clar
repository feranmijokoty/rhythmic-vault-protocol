;; Rhythmic-Vault-Protocol: Decentralized Audio Content Management Infrastructure
;; 
;; Enables distributed registration and administration of sonic digital assets
;; Supports creator rights allocation, listener access control, and collaborative grouping
;; Implemented using Clarity for transparency and immutable asset tracking

;; ------------------------------------------------------------
;; System Error Response Codes
;; ------------------------------------------------------------
(define-constant RESPONSE-INVALID-INPUT-SIZE (err u301))      ;; Invalid input parameter dimensions
(define-constant RESPONSE-DUPLICATE-RECORD (err u302))       ;; Attempt to create existing record
(define-constant RESPONSE-INVALID-IDENTIFIER (err u303))     ;; Invalid naming convention used
(define-constant RESPONSE-LENGTH-CONSTRAINT-VIOLATION (err u304)) ;; Input exceeds size limitations
(define-constant RESPONSE-INSUFFICIENT-PERMISSIONS (err u305)) ;; Caller lacks required permissions
(define-constant RESPONSE-ACCESS-REQUEST-DENIED (err u306))   ;; Permission request was rejected
(define-constant RESPONSE-ADMIN-PRIVILEGE-REQUIRED (err u307)) ;; Administrator access needed
(define-constant RESPONSE-FORBIDDEN-OPERATION (err u308))     ;; Operation not permitted by system rules

;; ------------------------------------------------------------
;; Administrative Configuration Constants
;; ------------------------------------------------------------
(define-constant ENGINE-ADMINISTRATOR tx-sender)              ;; System administrator designation

;; ------------------------------------------------------------
;; Global State Tracking Variables
;; ------------------------------------------------------------
(define-data-var total-registered-tracks uint u0)            ;; Counter for registered audio tracks
(define-data-var total-collaborative-groups uint u0)         ;; Counter for collaborative track groups

;; ------------------------------------------------------------
;; Primary Data Storage Maps
;; ------------------------------------------------------------

;; Track ownership and metadata registry
(define-map audio-track-registry
    {track-identifier: uint}
    {
        track-title: (string-ascii 64),
        artist-name: (string-ascii 32),
        current-owner: principal,
        duration-in-seconds: uint,
        registration-block-height: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Listener permission control system
(define-map listener-access-rights
    {track-id: uint, listener-address: principal}
    {permission-status: bool}
)

;; Personal playlist collections
(define-map user-playlist-collections
    {owner: principal, playlist-identifier: uint}
    {
        playlist-name: (string-ascii 64),
        playlist-description: (string-ascii 128),
        created-at-block: uint,
        last-modified-block: uint,
        track-count: uint,
        public-visibility: bool
    }
)

;; Playlist composition tracking
(define-map playlist-track-membership
    {playlist-owner: principal, playlist-id: uint, track-id: uint}
    {
        added-at-block: uint,
        position-index: uint
    }
)

;; User playlist counters
(define-map user-playlist-counters
    {user-address: principal}
    {most-recent-playlist-id: uint}
)

;; Collaborative group registry
(define-map collaborative-group-registry
    {group-identifier: uint}
    {
        group-name: (string-ascii 64),
        group-description: (string-ascii 256),
        group-creator: principal,
        musical-style: (string-ascii 32),
        established-block: uint,
        updated-block: uint,
        member-track-count: uint,
        accepts-collaborators: bool
    }
)

;; Group membership tracking
(define-map group-member-registry
    {group-id: uint, member-address: principal}
    {
        active-member: bool,
        joined-block: uint,
        creator-privileges: bool
    }
)

;; Group track associations
(define-map group-track-associations
    {group-id: uint, track-id: uint}
    {
        contributing-member: principal,
        inclusion-block: uint
    }
)

;; Permission grant audit trail
(define-map access-grant-history
    {track-id: uint, grantor-address: principal, grantee-address: principal}
    {
        granted-block: uint,
        revoked-block: uint,
        currently-active: bool
    }
)

;; Track evaluation and rating system
(define-map track-evaluation-registry
    {track-id: uint, reviewer-address: principal}
    {
        rating-value: uint,
        review-text: (optional (string-ascii 256)),
        last-update-block: uint,
        first-review-block: uint
    }
)

;; Aggregated evaluation metrics
(define-map track-rating-aggregates
    {track-id: uint}
    {
        total-review-count: uint,
        most-recent-review-block: uint
    }
)

;; ------------------------------------------------------------
;; Internal Validation Functions
;; ------------------------------------------------------------

;; Confirms track existence in registry
(define-private (verify-track-exists (track-id uint))
    (is-some (map-get? audio-track-registry {track-identifier: track-id}))
)

;; Validates track ownership permissions
(define-private (confirm-track-ownership (track-id uint) (user-address principal))
    (match (map-get? audio-track-registry {track-identifier: track-id})
        track-record (is-eq (get current-owner track-record) user-address)
        false
    )
)

;; Extracts track duration from registry
(define-private (extract-track-duration (track-id uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? audio-track-registry {track-identifier: track-id})
        )
    )
)

;; Validates individual metadata tag format
(define-private (validate-metadata-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (< (len tag) u25)
    )
)

;; Validates complete metadata tag collection
(define-private (validate-metadata-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-metadata-tag tag-list)) (len tag-list))
    )
)

;; Retrieves user's most recent playlist identifier
(define-private (get-user-latest-playlist-id (user-address principal))
    (get most-recent-playlist-id (default-to {most-recent-playlist-id: u0} 
        (map-get? user-playlist-counters {user-address: user-address})))
)

;; Prepares track data for batch processing
(define-private (format-track-for-processing (track-id uint))
    {track-id: track-id}
)

;; Integrates track into collaborative group during batch operations
(define-private (add-track-to-group-batch (track-data {track-id: uint}))
    (let
        ((track-id (get track-id track-data)))
        (and 
            (verify-track-exists track-id)
            (map-insert group-track-associations
                {group-id: (var-get total-collaborative-groups), track-id: track-id}
                {
                    contributing-member: tx-sender,
                    inclusion-block: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Public Interface Functions
;; ------------------------------------------------------------

;; Registers new audio track in the system
(define-public (register-new-audio-track 
        (track-title (string-ascii 64))
        (artist-name (string-ascii 32))
        (duration-seconds uint)
        (genre-category (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-track-id (+ (var-get total-registered-tracks) u1)))

        ;; Input parameter validation
        (asserts! (and (> (len track-title) u0) (< (len track-title) u65)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> (len artist-name) u0) (< (len artist-name) u33)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> duration-seconds u0) (< duration-seconds u10000)) RESPONSE-LENGTH-CONSTRAINT-VIOLATION)
        (asserts! (and (> (len genre-category) u0) (< (len genre-category) u33)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-collection metadata-tags) RESPONSE-INVALID-IDENTIFIER)

        ;; Insert new track record
        (map-insert audio-track-registry
            {track-identifier: next-track-id}
            {
                track-title: track-title,
                artist-name: artist-name,
                current-owner: tx-sender,
                duration-in-seconds: duration-seconds,
                registration-block-height: block-height,
                genre-classification: genre-category,
                metadata-tags: metadata-tags
            }
        )

        ;; Grant initial access to creator
        (map-insert listener-access-rights
            {track-id: next-track-id, listener-address: tx-sender}
            {permission-status: true}
        )

        ;; Update global counter
        (var-set total-registered-tracks next-track-id)
        (ok next-track-id)
    )
)

;; Removes track from registry system
(define-public (unregister-audio-track (track-id uint))
    (let
        ((track-record (unwrap! (map-get? audio-track-registry {track-identifier: track-id}) RESPONSE-INVALID-INPUT-SIZE)))

        ;; Authorization and existence validation
        (asserts! (verify-track-exists track-id) RESPONSE-INVALID-INPUT-SIZE)
        (asserts! (is-eq (get current-owner track-record) tx-sender) RESPONSE-INSUFFICIENT-PERMISSIONS)

        ;; Remove track and associated access
        (map-delete audio-track-registry {track-identifier: track-id})
        (map-delete listener-access-rights {track-id: track-id, listener-address: tx-sender})
        (ok true)
    )
)

;; Transfers ownership rights to new principal
(define-public (transfer-track-ownership (track-id uint) (recipient-address principal))
    (let
        ((track-record (unwrap! (map-get? audio-track-registry {track-identifier: track-id}) RESPONSE-INVALID-INPUT-SIZE)))

        ;; Ownership and existence validation
        (asserts! (verify-track-exists track-id) RESPONSE-INVALID-INPUT-SIZE)
        (asserts! (is-eq (get current-owner track-record) tx-sender) RESPONSE-INSUFFICIENT-PERMISSIONS)

        ;; Execute ownership transfer
        (map-set audio-track-registry
            {track-identifier: track-id}
            (merge track-record {current-owner: recipient-address})
        )
        (ok true)
    )
)

;; Modifies existing track metadata and properties
(define-public (modify-track-properties 
        (track-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((track-record (unwrap! (map-get? audio-track-registry {track-identifier: track-id}) RESPONSE-INVALID-INPUT-SIZE)))

        ;; Permission and input validation
        (asserts! (verify-track-exists track-id) RESPONSE-INVALID-INPUT-SIZE)
        (asserts! (is-eq (get current-owner track-record) tx-sender) RESPONSE-INSUFFICIENT-PERMISSIONS)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) RESPONSE-LENGTH-CONSTRAINT-VIOLATION)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-collection updated-tags) RESPONSE-INVALID-IDENTIFIER)

        ;; Apply modifications to track record
        (map-set audio-track-registry
            {track-identifier: track-id}
            (merge track-record {
                track-title: updated-title,
                duration-in-seconds: updated-duration,
                genre-classification: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Authorizes listener access to specific track
(define-public (authorize-track-access 
        (track-id uint)
        (target-listener principal)
    )
    (let
        ((track-record (unwrap! (map-get? audio-track-registry {track-identifier: track-id}) RESPONSE-INVALID-INPUT-SIZE)))

        ;; Permission validation
        (asserts! (verify-track-exists track-id) RESPONSE-INVALID-INPUT-SIZE)
        (asserts! (is-eq (get current-owner track-record) tx-sender) RESPONSE-INSUFFICIENT-PERMISSIONS)
        (asserts! (not (is-eq tx-sender target-listener)) RESPONSE-INVALID-IDENTIFIER)

        ;; Prevent duplicate authorization
        (asserts! (is-none (map-get? listener-access-rights {track-id: track-id, listener-address: target-listener})) 
                 RESPONSE-DUPLICATE-RECORD)

        ;; Create access authorization
        (map-insert listener-access-rights
            {track-id: track-id, listener-address: target-listener}
            {permission-status: true}
        )

        ;; Log authorization in audit trail
        (map-insert access-grant-history
            {track-id: track-id, grantor-address: tx-sender, grantee-address: target-listener}
            {
                granted-block: block-height,
                revoked-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Withdraws previously granted track access
(define-public (withdraw-track-access 
        (track-id uint)
        (target-listener principal)
    )
    (let
        ((track-record (unwrap! (map-get? audio-track-registry {track-identifier: track-id}) RESPONSE-INVALID-INPUT-SIZE))
         (grant-record (unwrap! (map-get? access-grant-history {track-id: track-id, grantor-address: tx-sender, grantee-address: target-listener}) RESPONSE-INVALID-INPUT-SIZE)))

        ;; Permission and status validation
        (asserts! (verify-track-exists track-id) RESPONSE-INVALID-INPUT-SIZE)
        (asserts! (is-eq (get current-owner track-record) tx-sender) RESPONSE-INSUFFICIENT-PERMISSIONS)
        (asserts! (get currently-active grant-record) RESPONSE-ACCESS-REQUEST-DENIED)

        (ok true)
    )
)

;; Records listener evaluation and commentary
(define-public (record-track-evaluation 
        (track-id uint)
        (rating-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((track-record (unwrap! (map-get? audio-track-registry {track-identifier: track-id}) RESPONSE-INVALID-INPUT-SIZE))
         (access-record (default-to {permission-status: false} (map-get? listener-access-rights {track-id: track-id, listener-address: tx-sender})))
         (previous-evaluation (map-get? track-evaluation-registry {track-id: track-id, reviewer-address: tx-sender})))

        ;; Access and input validation
        (asserts! (verify-track-exists track-id) RESPONSE-INVALID-INPUT-SIZE)
        (asserts! (or 
                    (is-eq (get current-owner track-record) tx-sender)
                    (get permission-status access-record)
                  ) 
                RESPONSE-ACCESS-REQUEST-DENIED)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) RESPONSE-INVALID-IDENTIFIER)

        ;; Commentary length validation when provided
        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (< (len (default-to "" review-commentary)) u257)
                      ) 
                    RESPONSE-INVALID-IDENTIFIER)
            true
        )

        ;; Update or create evaluation record
        (if (is-some previous-evaluation)
            ;; Modify existing evaluation
            (map-set track-evaluation-registry
                {track-id: track-id, reviewer-address: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-update-block: block-height,
                    first-review-block: (get first-review-block (unwrap! previous-evaluation RESPONSE-INVALID-INPUT-SIZE))
                }
            )
            ;; Create initial evaluation
            (map-insert track-evaluation-registry
                {track-id: track-id, reviewer-address: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-update-block: block-height,
                    first-review-block: block-height
                }
            )
        )

        ;; Update aggregate statistics
        (match (map-get? track-rating-aggregates {track-id: track-id})
            current-stats (map-set track-rating-aggregates
                {track-id: track-id}
                (merge current-stats {
                    total-review-count: (if (is-some previous-evaluation) 
                                      (get total-review-count current-stats) 
                                      (+ (get total-review-count current-stats) u1)),
                    most-recent-review-block: block-height
                })
            )
            (map-insert track-rating-aggregates
                {track-id: track-id}
                {
                    total-review-count: u1,
                    most-recent-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Incorporates track into personal playlist
(define-public (incorporate-track-into-playlist 
        (playlist-id uint)
        (track-id uint)
    )
    (let
        ((playlist-record (unwrap! (map-get? user-playlist-collections {owner: tx-sender, playlist-identifier: playlist-id}) RESPONSE-INVALID-INPUT-SIZE))
         (track-record (unwrap! (map-get? audio-track-registry {track-identifier: track-id}) RESPONSE-INVALID-INPUT-SIZE))
         (access-record (default-to {permission-status: false} (map-get? listener-access-rights {track-id: track-id, listener-address: tx-sender}))))

        ;; Existence and permission validation
        (asserts! (verify-track-exists track-id) RESPONSE-INVALID-INPUT-SIZE)
        (asserts! (or 
                    (is-eq (get current-owner track-record) tx-sender)
                    (get permission-status access-record)
                  ) 
                RESPONSE-ACCESS-REQUEST-DENIED)

        ;; Prevent duplicate additions
        (asserts! (is-none (map-get? playlist-track-membership {playlist-owner: tx-sender, playlist-id: playlist-id, track-id: track-id})) 
                 RESPONSE-DUPLICATE-RECORD)

        (ok true)
    )
)

;; Creates collaborative track group with initial members
(define-public (establish-collaborative-track-group
        (group-name (string-ascii 64))
        (group-description (string-ascii 256))
        (musical-style (string-ascii 32))
        (founding-tracks (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((next-group-id (+ (var-get total-collaborative-groups) u1))
         (verified-tracks (filter verify-track-exists founding-tracks)))

        ;; Input parameter validation
        (asserts! (and (> (len group-name) u0) (< (len group-name) u65)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> (len group-description) u0) (< (len group-description) u257)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> (len musical-style) u0) (< (len musical-style) u33)) RESPONSE-INVALID-IDENTIFIER)

        ;; Register group creator as founding member
        (map-insert group-member-registry
            {group-id: next-group-id, member-address: tx-sender}
            {
                active-member: true,
                joined-block: block-height,
                creator-privileges: true
            }
        )

        ;; Process founding track additions
        (map add-track-to-group-batch (map format-track-for-processing verified-tracks))

        ;; Increment global group counter
        (var-set total-collaborative-groups next-group-id)

        (ok next-group-id)
    )
)

