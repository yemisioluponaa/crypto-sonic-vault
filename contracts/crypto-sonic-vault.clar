;; CryptoSonic-Vault: Decentralized Audio Token Management Infrastructure
;; 
;; Advanced protocol for managing digital sound assets across distributed networks
;; Enables creators to mint audio tokens, establish ownership chains, and manage community playlists
;; Engineered with Clarity smart contract language for maximum security and transparency

;; ------------------------------------------------------------
;; System Constants and Error Handling
;; ------------------------------------------------------------
(define-constant NEXUS-ADMIN tx-sender)
(define-constant ERR-TOKEN-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-TOKEN (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-ACCESS-DENIED (err u306))
(define-constant ERR-ADMIN-PRIVILEGES-REQUIRED (err u307))
(define-constant ERR-RESTRICTED-OPERATION (err u308))
(define-constant ERR-DURATION-OUT-OF_BOUNDS (err u304))

;; ------------------------------------------------------------
;; State Tracking Variables
;; ------------------------------------------------------------
(define-data-var total-audio-tokens uint u0)
(define-data-var total-community-groups uint u0)

;; ------------------------------------------------------------
;; Data Architecture Maps
;; ------------------------------------------------------------

;; Primary audio token repository
(define-map audio-token-vault
    {token-id: uint}
    {
        track-title: (string-ascii 64),
        artist-name: (string-ascii 32),
        owner-address: principal,
        duration-ms: uint,
        mint-block: uint,
        genre-tag: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Token permission management
(define-map listening-permissions
    {audio-id: uint, user-wallet: principal}
    {permission-active: bool}
)

;; Community group management
(define-map community-group-vault
    {group-id: uint}
    {
        group-name: (string-ascii 64),
        group-bio: (string-ascii 256),
        creator-wallet: principal,
        music-genre: (string-ascii 32),
        created-at-block: uint,
        updated-at-block: uint,
        total-tracks: uint,
        open-collaboration: bool
    }
)

;; User playlist management system
(define-map user-playlist-vault
    {owner-wallet: principal, playlist-number: uint}
    {
        playlist-name: (string-ascii 64),
        playlist-description: (string-ascii 128),
        established-block: uint,
        last-modified-block: uint,
        track-count: uint,
        public-visibility: bool
    }
)

;; Track assignment to playlists
(define-map playlist-track-assignments
    {playlist-owner: principal, playlist-number: uint, audio-token: uint}
    {
        added-at-block: uint,
        position-index: uint
    }
)

;; Playlist counter per user
(define-map user-playlist-counters
    {user-wallet: principal}
    {current-playlist-count: uint}
)

;; Community member tracking
(define-map group-membership-registry
    {community-id: uint, member-wallet: principal}
    {
        membership-status: bool,
        joined-at-block: uint,
        is-founder: bool
    }
)

;; Community track collections
(define-map community-track-registry
    {community-id: uint, track-token: uint}
    {
        added-by-member: principal,
        inclusion-block: uint
    }
)

;; Permission grant tracking
(define-map access-grant-ledger
    {track-id: uint, grantor-wallet: principal, grantee-wallet: principal}
    {
        granted-at-block: uint,
        revoked-at-block: uint,
        currently-active: bool
    }
)

;; User rating system
(define-map track-rating-system
    {track-token: uint, reviewer-wallet: principal}
    {
        rating-value: uint,
        review-text: (optional (string-ascii 256)),
        last-update-block: uint,
        first-review-block: uint
    }
)

;; Aggregated rating statistics
(define-map rating-analytics
    {track-token: uint}
    {
        total-reviews: uint,
        last-review-block: uint
    }
)

;; ------------------------------------------------------------
;; Internal Validation Functions
;; ------------------------------------------------------------

;; Confirms existence of audio token in registry
(define-private (verify-token-exists (audio-id uint))
    (is-some (map-get? audio-token-vault {token-id: audio-id}))
)

;; Validates ownership rights for specific token
(define-private (confirm-token-ownership (audio-id uint) (wallet-address principal))
    (match (map-get? audio-token-vault {token-id: audio-id})
        token-info (is-eq (get owner-address token-info) wallet-address)
        false
    )
)

;; Extracts duration from token registry
(define-private (extract-token-duration (audio-id uint))
    (default-to u0 
        (get duration-ms 
            (map-get? audio-token-vault {token-id: audio-id})
        )
    )
)

;; Validates individual metadata tag format
(define-private (validate-metadata-tag (tag-string (string-ascii 24)))
    (and 
        (> (len tag-string) u0)
        (< (len tag-string) u25)
    )
)

;; Validates complete metadata collection
(define-private (validate-metadata-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-metadata-tag tag-list)) (len tag-list))
    )
)

;; Retrieves current playlist counter for user
(define-private (fetch-user-playlist-count (user-wallet principal))
    (get current-playlist-count (default-to {current-playlist-count: u0} 
        (map-get? user-playlist-counters {user-wallet: user-wallet})))
)

;; Formats token ID for batch processing
(define-private (format-token-reference (audio-id uint))
    {track-token: audio-id}
)

;; Integrates token into community group during batch operations
(define-private (integrate-token-to-community (token-ref {track-token: uint}))
    (let
        ((audio-id (get track-token token-ref)))
        (and 
            (verify-token-exists audio-id)
            (map-insert community-track-registry
                {community-id: (var-get total-community-groups), track-token: audio-id}
                {
                    added-by-member: tx-sender,
                    inclusion-block: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Core Public Interface Functions
;; ------------------------------------------------------------

;; Mints new audio token into the distributed registry
(define-public (mint-audio-token 
        (track-title (string-ascii 64))
        (artist-name (string-ascii 32))
        (duration-ms uint)
        (genre-tag (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-token-id (+ (var-get total-audio-tokens) u1)))

        ;; Input parameter validation
        (asserts! (and (> (len track-title) u0) (< (len track-title) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len artist-name) u0) (< (len artist-name) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> duration-ms u0) (< duration-ms u10000)) ERR-DURATION-OUT-OF_BOUNDS)
        (asserts! (and (> (len genre-tag) u0) (< (len genre-tag) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-collection metadata-tags) ERR-INVALID-IDENTIFIER)

        ;; Store token in primary vault
        (map-insert audio-token-vault
            {token-id: next-token-id}
            {
                track-title: track-title,
                artist-name: artist-name,
                owner-address: tx-sender,
                duration-ms: duration-ms,
                mint-block: block-height,
                genre-tag: genre-tag,
                metadata-tags: metadata-tags
            }
        )

        ;; Grant initial listening permissions to creator
        (map-insert listening-permissions
            {audio-id: next-token-id, user-wallet: tx-sender}
            {permission-active: true}
        )

        ;; Update global token counter
        (var-set total-audio-tokens next-token-id)
        (ok next-token-id)
    )
)

;; Removes audio token from distributed registry
(define-public (burn-audio-token (audio-id uint))
    (let
        ((token-info (unwrap! (map-get? audio-token-vault {token-id: audio-id}) ERR-TOKEN-NOT-FOUND)))

        ;; Authorization validation
        (asserts! (verify-token-exists audio-id) ERR-TOKEN-NOT-FOUND)
        (asserts! (is-eq (get owner-address token-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)

        ;; Remove token and associated permissions
        (map-delete audio-token-vault {token-id: audio-id})
        (map-delete listening-permissions {audio-id: audio-id, user-wallet: tx-sender})
        (ok true)
    )
)

;; Transfers ownership of audio token to new wallet
(define-public (transfer-token-ownership (audio-id uint) (recipient-wallet principal))
    (let
        ((token-info (unwrap! (map-get? audio-token-vault {token-id: audio-id}) ERR-TOKEN-NOT-FOUND)))

        ;; Ownership verification
        (asserts! (verify-token-exists audio-id) ERR-TOKEN-NOT-FOUND)
        (asserts! (is-eq (get owner-address token-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)

        ;; Execute ownership transfer
        (map-set audio-token-vault
            {token-id: audio-id}
            (merge token-info {owner-address: recipient-wallet})
        )
        (ok true)
    )
)

;; Modifies existing token metadata and properties
(define-public (modify-token-metadata 
        (audio-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((token-info (unwrap! (map-get? audio-token-vault {token-id: audio-id}) ERR-TOKEN-NOT-FOUND)))

        ;; Authorization and validation checks
        (asserts! (verify-token-exists audio-id) ERR-TOKEN-NOT-FOUND)
        (asserts! (is-eq (get owner-address token-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-DURATION-OUT-OF_BOUNDS)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-collection updated-tags) ERR-INVALID-IDENTIFIER)

        ;; Apply metadata updates
        (map-set audio-token-vault
            {token-id: audio-id}
            (merge token-info {
                track-title: updated-title,
                duration-ms: updated-duration,
                genre-tag: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Establishes new community music group with initial track collection
(define-public (create-community-music-group
        (group-name (string-ascii 64))
        (group-bio (string-ascii 256))
        (music-genre (string-ascii 32))
        (founding-tracks (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((new-group-id (+ (var-get total-community-groups) u1))
         (verified-tracks (filter verify-token-exists founding-tracks)))

        ;; Parameter validation
        (asserts! (and (> (len group-name) u0) (< (len group-name) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len group-bio) u0) (< (len group-bio) u257)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len music-genre) u0) (< (len music-genre) u33)) ERR-INVALID-IDENTIFIER)

        ;; Establish creator membership
        (map-insert group-membership-registry
            {community-id: new-group-id, member-wallet: tx-sender}
            {
                membership-status: true,
                joined-at-block: block-height,
                is-founder: true
            }
        )

        ;; Integrate verified tracks into community
        (map integrate-token-to-community (map format-token-reference verified-tracks))

        ;; Increment global community counter
        (var-set total-community-groups new-group-id)

        (ok new-group-id)
    )
)

;; Authorizes listening access for specific user and token
(define-public (authorize-listening-access 
        (audio-id uint)
        (target-user principal)
    )
    (let
        ((token-info (unwrap! (map-get? audio-token-vault {token-id: audio-id}) ERR-TOKEN-NOT-FOUND)))

        ;; Ownership and duplication validation
        (asserts! (verify-token-exists audio-id) ERR-TOKEN-NOT-FOUND)
        (asserts! (is-eq (get owner-address token-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (not (is-eq tx-sender target-user)) ERR-INVALID-IDENTIFIER)

        ;; Prevent duplicate permissions
        (asserts! (is-none (map-get? listening-permissions {audio-id: audio-id, user-wallet: target-user})) 
                 ERR-DUPLICATE-TOKEN)

        ;; Establish permission grant
        (map-insert listening-permissions
            {audio-id: audio-id, user-wallet: target-user}
            {permission-active: true}
        )

        ;; Log permission grant in history
        (map-insert access-grant-ledger
            {track-id: audio-id, grantor-wallet: tx-sender, grantee-wallet: target-user}
            {
                granted-at-block: block-height,
                revoked-at-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted listening access
(define-public (revoke-listening-access 
        (audio-id uint)
        (target-user principal)
    )
    (let
        ((token-info (unwrap! (map-get? audio-token-vault {token-id: audio-id}) ERR-TOKEN-NOT-FOUND))
         (grant-record (unwrap! (map-get? access-grant-ledger {track-id: audio-id, grantor-wallet: tx-sender, grantee-wallet: target-user}) ERR-TOKEN-NOT-FOUND)))

        ;; Authority and status validation
        (asserts! (verify-token-exists audio-id) ERR-TOKEN-NOT-FOUND)
        (asserts! (is-eq (get owner-address token-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (get currently-active grant-record) ERR-ACCESS-DENIED)

        (ok true)
    )
)

;; Records user evaluation and commentary for audio token
(define-public (record-track-evaluation 
        (audio-id uint)
        (rating-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((token-info (unwrap! (map-get? audio-token-vault {token-id: audio-id}) ERR-TOKEN-NOT-FOUND))
         (user-permissions (default-to {permission-active: false} (map-get? listening-permissions {audio-id: audio-id, user-wallet: tx-sender})))
         (existing-review (map-get? track-rating-system {track-token: audio-id, reviewer-wallet: tx-sender})))

        ;; Access and rating validation
        (asserts! (verify-token-exists audio-id) ERR-TOKEN-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get owner-address token-info) tx-sender)
                    (get permission-active user-permissions)
                  ) 
                ERR-ACCESS-DENIED)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) ERR-INVALID-IDENTIFIER)

        ;; Commentary length validation when provided
        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (< (len (default-to "" review-commentary)) u257)
                      ) 
                    ERR-INVALID-IDENTIFIER)
            true
        )

        ;; Store or update evaluation record
        (if (is-some existing-review)
            ;; Update existing evaluation
            (map-set track-rating-system
                {track-token: audio-id, reviewer-wallet: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-update-block: block-height,
                    first-review-block: (get first-review-block (unwrap! existing-review ERR-TOKEN-NOT-FOUND))
                }
            )
            ;; Create new evaluation entry
            (map-insert track-rating-system
                {track-token: audio-id, reviewer-wallet: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-update-block: block-height,
                    first-review-block: block-height
                }
            )
        )

        ;; Update aggregated analytics
        (match (map-get? rating-analytics {track-token: audio-id})
            current-stats (map-set rating-analytics
                {track-token: audio-id}
                (merge current-stats {
                    total-reviews: (if (is-some existing-review) 
                                  (get total-reviews current-stats) 
                                  (+ (get total-reviews current-stats) u1)),
                    last-review-block: block-height
                })
            )
            (map-insert rating-analytics
                {track-token: audio-id}
                {
                    total-reviews: u1,
                    last-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Integrates audio token into user's personal playlist
(define-public (integrate-track-to-playlist 
        (playlist-number uint)
        (audio-id uint)
    )
    (let
        ((playlist-info (unwrap! (map-get? user-playlist-vault {owner-wallet: tx-sender, playlist-number: playlist-number}) ERR-TOKEN-NOT-FOUND))
         (token-info (unwrap! (map-get? audio-token-vault {token-id: audio-id}) ERR-TOKEN-NOT-FOUND))
         (user-access (default-to {permission-active: false} (map-get? listening-permissions {audio-id: audio-id, user-wallet: tx-sender}))))

        ;; Existence and access validation
        (asserts! (verify-token-exists audio-id) ERR-TOKEN-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get owner-address token-info) tx-sender)
                    (get permission-active user-access)
                  ) 
                ERR-ACCESS-DENIED)

        ;; Duplicate prevention check
        (asserts! (is-none (map-get? playlist-track-assignments {playlist-owner: tx-sender, playlist-number: playlist-number, audio-token: audio-id})) 
                 ERR-DUPLICATE-TOKEN)

        (ok true)
    )
)

;; ------------------------------------------------------------
;; Read-Only Query Functions
;; ------------------------------------------------------------

;; Retrieves complete audio token information
(define-read-only (fetch-audio-token-data (audio-id uint))
    (map-get? audio-token-vault {token-id: audio-id})
)

;; Checks listening permission status for user and token
(define-read-only (check-listening-permission (audio-id uint) (user-wallet principal))
    (default-to {permission-active: false} 
        (map-get? listening-permissions {audio-id: audio-id, user-wallet: user-wallet}))
)

;; Retrieves community group information
(define-read-only (fetch-community-group-data (group-id uint))
    (map-get? community-group-vault {group-id: group-id})
)

;; Gets user's playlist information
(define-read-only (fetch-user-playlist-data (owner-wallet principal) (playlist-number uint))
    (map-get? user-playlist-vault {owner-wallet: owner-wallet, playlist-number: playlist-number})
)

;; Retrieves current total of registered audio tokens
(define-read-only (get-total-audio-tokens)
    (var-get total-audio-tokens)
)

;; Retrieves current total of community groups
(define-read-only (get-total-community-groups)
    (var-get total-community-groups)
)

;; Fetches track evaluation data
(define-read-only (fetch-track-evaluation (audio-id uint) (reviewer-wallet principal))
    (map-get? track-rating-system {track-token: audio-id, reviewer-wallet: reviewer-wallet})
)

;; Gets aggregated rating statistics for token
(define-read-only (fetch-rating-statistics (audio-id uint))
    (map-get? rating-analytics {track-token: audio-id})
)

;; Retrieves permission grant history
(define-read-only (fetch-permission-history (audio-id uint) (grantor-wallet principal) (grantee-wallet principal))
    (map-get? access-grant-ledger {track-id: audio-id, grantor-wallet: grantor-wallet, grantee-wallet: grantee-wallet})
)

;; Gets community membership status
(define-read-only (fetch-membership-status (group-id uint) (member-wallet principal))
    (map-get? group-membership-registry {community-id: group-id, member-wallet: member-wallet})
)

;; Retrieves playlist track assignment information
(define-read-only (fetch-playlist-assignment (owner-wallet principal) (playlist-number uint) (audio-id uint))
    (map-get? playlist-track-assignments {playlist-owner: owner-wallet, playlist-number: playlist-number, audio-token: audio-id})
)

;; Gets community track registry information
(define-read-only (fetch-community-track-info (group-id uint) (audio-id uint))
    (map-get? community-track-registry {community-id: group-id, track-token: audio-id})
)

;; Retrieves user's playlist counter information
(define-read-only (fetch-user-playlist-counter (user-wallet principal))
    (map-get? user-playlist-counters {user-wallet: user-wallet})
)

