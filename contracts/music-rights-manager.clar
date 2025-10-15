;; Music Rights Manager Smart Contract
;; Manage music intellectual property rights, handle licensing agreements, track usage across platforms,
;; split royalties among collaborators, and ensure proper attribution

;; Data Maps
(define-map music-tracks
    { track-id: uint }
    {
        title: (string-ascii 100),
        artist: principal,
        created-at: uint,
        duration: uint,
        genre: (string-ascii 50),
        isrc: (string-ascii 20),
        copyright-holder: principal,
        metadata-uri: (string-utf8 200),
        is-active: bool
    }
)

(define-map track-collaborators
    { track-id: uint, collaborator: principal }
    {
        role: (string-ascii 50),
        share-percentage: uint,
        contribution-type: (string-ascii 100),
        verified: bool
    }
)

(define-map licensing-agreements
    { track-id: uint, licensee: principal }
    {
        license-type: (string-ascii 50),
        start-date: uint,
        end-date: uint,
        royalty-rate: uint,
        territory: (string-ascii 100),
        usage-rights: (string-ascii 200),
        is-active: bool
    }
)

(define-map platform-usage
    { track-id: uint, platform: (string-ascii 50) }
    {
        total-plays: uint,
        total-revenue: uint,
        last-updated: uint,
        verified: bool
    }
)

(define-map royalty-distributions
    { track-id: uint, period: uint }
    {
        total-revenue: uint,
        distributed-amount: uint,
        distribution-date: uint,
        beneficiary-count: uint,
        status: (string-ascii 20)
    }
)

;; Data Variables
(define-data-var next-track-id uint u1)
(define-data-var contract-owner principal tx-sender)
(define-data-var platform-fee-rate uint u500) ;; 5% in basis points

;; Constants
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-track-not-found (err u102))
(define-constant err-invalid-percentage (err u103))
(define-constant err-collaborator-exists (err u104))
(define-constant err-license-not-found (err u105))
(define-constant err-invalid-date (err u106))
(define-constant err-insufficient-balance (err u107))
(define-constant err-distribution-failed (err u108))
(define-constant err-invalid-share (err u109))
(define-constant err-track-inactive (err u110))

;; Track Management Functions

(define-public (register-track (title (string-ascii 100)) (duration uint) (genre (string-ascii 50)) (isrc (string-ascii 20)) (metadata-uri (string-utf8 200)))
    (let ((track-id (var-get next-track-id)))
        (map-insert music-tracks
            { track-id: track-id }
            {
                title: title,
                artist: tx-sender,
                created-at: stacks-block-height,
                duration: duration,
                genre: genre,
                isrc: isrc,
                copyright-holder: tx-sender,
                metadata-uri: metadata-uri,
                is-active: true
            }
        )
        (var-set next-track-id (+ track-id u1))
        (ok track-id)
    )
)

(define-read-only (get-track-info (track-id uint))
    (map-get? music-tracks { track-id: track-id })
)

(define-public (update-track-metadata (track-id uint) (new-metadata-uri (string-utf8 200)))
    (let ((track (unwrap! (get-track-info track-id) err-track-not-found)))
        (asserts! (is-eq tx-sender (get artist track)) err-not-authorized)
        (map-set music-tracks
            { track-id: track-id }
            (merge track { metadata-uri: new-metadata-uri })
        )
        (ok true)
    )
)

(define-public (deactivate-track (track-id uint))
    (let ((track (unwrap! (get-track-info track-id) err-track-not-found)))
        (asserts! (is-eq tx-sender (get artist track)) err-not-authorized)
        (map-set music-tracks
            { track-id: track-id }
            (merge track { is-active: false })
        )
        (ok true)
    )
)

;; Collaborator Management Functions

(define-public (add-collaborator (track-id uint) (collaborator principal) (role (string-ascii 50)) (share-percentage uint) (contribution-type (string-ascii 100)))
    (let ((track (unwrap! (get-track-info track-id) err-track-not-found)))
        (asserts! (is-eq tx-sender (get artist track)) err-not-authorized)
        (asserts! (<= share-percentage u10000) err-invalid-percentage) ;; Max 100%
        (asserts! (is-none (map-get? track-collaborators { track-id: track-id, collaborator: collaborator })) err-collaborator-exists)
        (map-insert track-collaborators
            { track-id: track-id, collaborator: collaborator }
            {
                role: role,
                share-percentage: share-percentage,
                contribution-type: contribution-type,
                verified: false
            }
        )
        (ok true)
    )
)

(define-public (verify-collaborator (track-id uint) (collaborator principal))
    (let ((track (unwrap! (get-track-info track-id) err-track-not-found))
          (collab-info (unwrap! (map-get? track-collaborators { track-id: track-id, collaborator: collaborator }) err-not-authorized)))
        (asserts! (is-eq tx-sender (get artist track)) err-not-authorized)
        (map-set track-collaborators
            { track-id: track-id, collaborator: collaborator }
            (merge collab-info { verified: true })
        )
        (ok true)
    )
)

(define-read-only (get-collaborator-info (track-id uint) (collaborator principal))
    (map-get? track-collaborators { track-id: track-id, collaborator: collaborator })
)

;; Licensing Functions

(define-public (create-license (track-id uint) (licensee principal) (license-type (string-ascii 50)) (start-date uint) (end-date uint) (royalty-rate uint) (territory (string-ascii 100)) (usage-rights (string-ascii 200)))
    (let ((track (unwrap! (get-track-info track-id) err-track-not-found)))
        (asserts! (is-eq tx-sender (get copyright-holder track)) err-not-authorized)
        (asserts! (> end-date start-date) err-invalid-date)
        (asserts! (<= royalty-rate u10000) err-invalid-percentage)
        (map-insert licensing-agreements
            { track-id: track-id, licensee: licensee }
            {
                license-type: license-type,
                start-date: start-date,
                end-date: end-date,
                royalty-rate: royalty-rate,
                territory: territory,
                usage-rights: usage-rights,
                is-active: true
            }
        )
        (ok true)
    )
)

(define-public (revoke-license (track-id uint) (licensee principal))
    (let ((track (unwrap! (get-track-info track-id) err-track-not-found))
          (license (unwrap! (map-get? licensing-agreements { track-id: track-id, licensee: licensee }) err-license-not-found)))
        (asserts! (is-eq tx-sender (get copyright-holder track)) err-not-authorized)
        (map-set licensing-agreements
            { track-id: track-id, licensee: licensee }
            (merge license { is-active: false })
        )
        (ok true)
    )
)

(define-read-only (get-license-info (track-id uint) (licensee principal))
    (map-get? licensing-agreements { track-id: track-id, licensee: licensee })
)

;; Platform Usage Tracking Functions

(define-public (update-platform-usage (track-id uint) (platform (string-ascii 50)) (plays uint) (revenue uint))
    (let ((track (unwrap! (get-track-info track-id) err-track-not-found))
          (current-usage (default-to 
              { total-plays: u0, total-revenue: u0, last-updated: u0, verified: false }
              (map-get? platform-usage { track-id: track-id, platform: platform }))))
        ;; Only authorized parties can update usage
        (asserts! (or (is-eq tx-sender (get artist track))
                     (is-eq tx-sender (var-get contract-owner))) err-not-authorized)
        (map-set platform-usage
            { track-id: track-id, platform: platform }
            {
                total-plays: (+ (get total-plays current-usage) plays),
                total-revenue: (+ (get total-revenue current-usage) revenue),
                last-updated: stacks-block-height,
                verified: true
            }
        )
        (ok true)
    )
)

(define-read-only (get-platform-usage (track-id uint) (platform (string-ascii 50)))
    (map-get? platform-usage { track-id: track-id, platform: platform })
)

;; Revenue Distribution Functions

(define-public (distribute-royalties (track-id uint) (period uint) (total-revenue uint))
    (let ((track (unwrap! (get-track-info track-id) err-track-not-found))
          (platform-fee (/ (* total-revenue (var-get platform-fee-rate)) u10000))
          (distributable-amount (- total-revenue platform-fee)))
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (asserts! (get is-active track) err-track-inactive)
        
        ;; Record distribution
        (map-insert royalty-distributions
            { track-id: track-id, period: period }
            {
                total-revenue: total-revenue,
                distributed-amount: distributable-amount,
                distribution-date: stacks-block-height,
                beneficiary-count: u1, ;; Will be calculated based on collaborators
                status: "completed"
            }
        )
        (ok distributable-amount)
    )
)

(define-read-only (get-royalty-distribution (track-id uint) (period uint))
    (map-get? royalty-distributions { track-id: track-id, period: period })
)

;; Administrative Functions

(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (asserts! (<= new-rate u1000) err-invalid-percentage) ;; Max 10%
        (var-set platform-fee-rate new-rate)
        (ok true)
    )
)

(define-public (transfer-ownership (new-owner principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (var-set contract-owner new-owner)
        (ok true)
    )
)

;; Read-only helper functions

(define-read-only (get-next-track-id)
    (var-get next-track-id)
)

(define-read-only (get-contract-owner)
    (var-get contract-owner)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)
