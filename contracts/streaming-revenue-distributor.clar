;; Streaming Revenue Distributor Smart Contract
;; Collect streaming revenue from multiple platforms, calculate artist payouts in real-time,
;; distribute funds to rights holders, handle fan tipping, and provide transparent analytics

;; Data Maps
(define-map revenue-pools
    { pool-id: uint }
    {
        track-id: uint,
        platform: (string-ascii 50),
        total-revenue: uint,
        total-streams: uint,
        period-start: uint,
        period-end: uint,
        distribution-status: (string-ascii 20),
        created-by: principal
    }
)

(define-map artist-earnings
    { artist: principal, pool-id: uint }
    {
        gross-amount: uint,
        net-amount: uint,
        platform-fee: uint,
        distribution-fee: uint,
        claimed: bool,
        claim-date: (optional uint)
    }
)

(define-map fan-tips
    { tip-id: uint }
    {
        from-fan: principal,
        to-artist: principal,
        track-id: uint,
        amount: uint,
        message: (string-utf8 280),
        timestamp: uint,
        claimed: bool
    }
)

(define-map streaming-analytics
    { track-id: uint, platform: (string-ascii 50), period: uint }
    {
        total-streams: uint,
        unique-listeners: uint,
        revenue-generated: uint,
        avg-completion-rate: uint,
        top-demographics: (string-ascii 100),
        last-updated: uint
    }
)

(define-map payment-schedules
    { schedule-id: uint }
    {
        artist: principal,
        frequency: (string-ascii 20), ;; daily, weekly, monthly
        minimum-threshold: uint,
        auto-claim: bool,
        next-payment: uint,
        is-active: bool
    }
)

(define-map platform-integrations
    { platform: (string-ascii 50) }
    {
        api-endpoint: (string-utf8 200),
        fee-rate: uint,
        revenue-share: uint,
        is-verified: bool,
        last-sync: uint,
        total-revenue-processed: uint
    }
)

;; Data Variables
(define-data-var next-pool-id uint u1)
(define-data-var next-tip-id uint u1)
(define-data-var next-schedule-id uint u1)
(define-data-var contract-owner principal tx-sender)
(define-data-var platform-fee-rate uint u300) ;; 3% in basis points
(define-data-var min-payout-threshold uint u1000000) ;; 1 STX minimum
(define-data-var emergency-pause bool false)

;; Constants
(define-constant err-owner-only (err u200))
(define-constant err-not-authorized (err u201))
(define-constant err-pool-not-found (err u202))
(define-constant err-insufficient-balance (err u203))
(define-constant err-already-claimed (err u204))
(define-constant err-below-threshold (err u205))
(define-constant err-invalid-percentage (err u206))
(define-constant err-emergency-pause (err u207))
(define-constant err-invalid-platform (err u208))
(define-constant err-schedule-not-found (err u209))
(define-constant err-tip-not-found (err u210))
(define-constant err-transfer-failed (err u211))

;; Revenue Pool Management Functions

(define-public (create-revenue-pool (track-id uint) (platform (string-ascii 50)) (total-revenue uint) (total-streams uint) (period-start uint) (period-end uint))
    (let ((pool-id (var-get next-pool-id)))
        (asserts! (not (var-get emergency-pause)) err-emergency-pause)
        (asserts! (> period-end period-start) (err u212))
        (asserts! (> total-revenue u0) (err u213))
        
        (map-insert revenue-pools
            { pool-id: pool-id }
            {
                track-id: track-id,
                platform: platform,
                total-revenue: total-revenue,
                total-streams: total-streams,
                period-start: period-start,
                period-end: period-end,
                distribution-status: "pending",
                created-by: tx-sender
            }
        )
        (var-set next-pool-id (+ pool-id u1))
        (ok pool-id)
    )
)

(define-read-only (get-revenue-pool (pool-id uint))
    (map-get? revenue-pools { pool-id: pool-id })
)

(define-public (update-pool-status (pool-id uint) (new-status (string-ascii 20)))
    (let ((pool (unwrap! (get-revenue-pool pool-id) err-pool-not-found)))
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (map-set revenue-pools
            { pool-id: pool-id }
            (merge pool { distribution-status: new-status })
        )
        (ok true)
    )
)

;; Artist Earnings Management

(define-public (calculate-artist-earnings (pool-id uint) (artist principal))
    (let ((pool (unwrap! (get-revenue-pool pool-id) err-pool-not-found))
          (gross-amount (get total-revenue pool))
          (platform-fee (/ (* gross-amount (var-get platform-fee-rate)) u10000))
          (distribution-fee (/ (* gross-amount u200) u10000)) ;; 2% distribution fee
          (net-amount (- gross-amount (+ platform-fee distribution-fee))))
        
        (asserts! (not (var-get emergency-pause)) err-emergency-pause)
        (asserts! (is-none (map-get? artist-earnings { artist: artist, pool-id: pool-id })) (err u214))
        
        (map-insert artist-earnings
            { artist: artist, pool-id: pool-id }
            {
                gross-amount: gross-amount,
                net-amount: net-amount,
                platform-fee: platform-fee,
                distribution-fee: distribution-fee,
                claimed: false,
                claim-date: none
            }
        )
        (ok net-amount)
    )
)

(define-public (claim-earnings (pool-id uint))
    (let ((earnings (unwrap! (map-get? artist-earnings { artist: tx-sender, pool-id: pool-id }) (err u215))))
        (asserts! (not (var-get emergency-pause)) err-emergency-pause)
        (asserts! (not (get claimed earnings)) err-already-claimed)
        (asserts! (>= (get net-amount earnings) (var-get min-payout-threshold)) err-below-threshold)
        
        ;; Transfer STX to artist
        (try! (stx-transfer? (get net-amount earnings) (as-contract tx-sender) tx-sender))
        
        ;; Mark as claimed
        (map-set artist-earnings
            { artist: tx-sender, pool-id: pool-id }
            (merge earnings { claimed: true, claim-date: (some stacks-block-height) })
        )
        (ok (get net-amount earnings))
    )
)

(define-read-only (get-artist-earnings (artist principal) (pool-id uint))
    (map-get? artist-earnings { artist: artist, pool-id: pool-id })
)

(define-read-only (get-pending-earnings (artist principal))
    ;; This would require iteration in a real implementation
    ;; For now, return a placeholder
    (ok u0)
)

;; Fan Tipping System

(define-public (send-tip (to-artist principal) (track-id uint) (amount uint) (message (string-utf8 280)))
    (let ((tip-id (var-get next-tip-id)))
        (asserts! (not (var-get emergency-pause)) err-emergency-pause)
        (asserts! (> amount u0) (err u216))
        
        ;; Transfer STX from fan to contract (escrow)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        (map-insert fan-tips
            { tip-id: tip-id }
            {
                from-fan: tx-sender,
                to-artist: to-artist,
                track-id: track-id,
                amount: amount,
                message: message,
                timestamp: stacks-block-height,
                claimed: false
            }
        )
        (var-set next-tip-id (+ tip-id u1))
        (ok tip-id)
    )
)

(define-public (claim-tip (tip-id uint))
    (let ((tip (unwrap! (map-get? fan-tips { tip-id: tip-id }) err-tip-not-found)))
        (asserts! (not (var-get emergency-pause)) err-emergency-pause)
        (asserts! (is-eq tx-sender (get to-artist tip)) err-not-authorized)
        (asserts! (not (get claimed tip)) err-already-claimed)
        
        ;; Transfer tip amount to artist (minus small processing fee)
        (let ((processing-fee (/ (get amount tip) u100)) ;; 1% processing fee
              (net-tip (- (get amount tip) processing-fee)))
            (try! (stx-transfer? net-tip (as-contract tx-sender) tx-sender))
            
            ;; Mark tip as claimed
            (map-set fan-tips
                { tip-id: tip-id }
                (merge tip { claimed: true })
            )
            (ok net-tip)
        )
    )
)

(define-read-only (get-tip-info (tip-id uint))
    (map-get? fan-tips { tip-id: tip-id })
)

;; Analytics Functions

(define-public (update-streaming-analytics (track-id uint) (platform (string-ascii 50)) (period uint) (streams uint) (unique-listeners uint) (revenue uint) (completion-rate uint) (demographics (string-ascii 100)))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (map-set streaming-analytics
            { track-id: track-id, platform: platform, period: period }
            {
                total-streams: streams,
                unique-listeners: unique-listeners,
                revenue-generated: revenue,
                avg-completion-rate: completion-rate,
                top-demographics: demographics,
                last-updated: stacks-block-height
            }
        )
        (ok true)
    )
)

(define-read-only (get-streaming-analytics (track-id uint) (platform (string-ascii 50)) (period uint))
    (map-get? streaming-analytics { track-id: track-id, platform: platform, period: period })
)

;; Payment Schedule Management

(define-public (create-payment-schedule (frequency (string-ascii 20)) (minimum-threshold uint) (auto-claim bool))
    (let ((schedule-id (var-get next-schedule-id)))
        (map-insert payment-schedules
            { schedule-id: schedule-id }
            {
                artist: tx-sender,
                frequency: frequency,
                minimum-threshold: minimum-threshold,
                auto-claim: auto-claim,
                next-payment: (+ stacks-block-height u144), ;; ~1 day in blocks
                is-active: true
            }
        )
        (var-set next-schedule-id (+ schedule-id u1))
        (ok schedule-id)
    )
)

(define-read-only (get-payment-schedule (schedule-id uint))
    (map-get? payment-schedules { schedule-id: schedule-id })
)

;; Platform Integration Functions

(define-public (add-platform-integration (platform (string-ascii 50)) (api-endpoint (string-utf8 200)) (fee-rate uint) (revenue-share uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (asserts! (<= fee-rate u1000) err-invalid-percentage) ;; Max 10%
        (asserts! (<= revenue-share u10000) err-invalid-percentage) ;; Max 100%
        
        (map-insert platform-integrations
            { platform: platform }
            {
                api-endpoint: api-endpoint,
                fee-rate: fee-rate,
                revenue-share: revenue-share,
                is-verified: false,
                last-sync: stacks-block-height,
                total-revenue-processed: u0
            }
        )
        (ok true)
    )
)

(define-read-only (get-platform-integration (platform (string-ascii 50)))
    (map-get? platform-integrations { platform: platform })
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

(define-public (set-min-payout-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (var-set min-payout-threshold new-threshold)
        (ok true)
    )
)

(define-public (toggle-emergency-pause)
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (var-set emergency-pause (not (var-get emergency-pause)))
        (ok (var-get emergency-pause))
    )
)

(define-public (withdraw-fees (amount uint) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
        (try! (stx-transfer? amount (as-contract tx-sender) recipient))
        (ok true)
    )
)

;; Read-only helper functions

(define-read-only (get-contract-balance)
    (stx-get-balance (as-contract tx-sender))
)

(define-read-only (get-next-pool-id)
    (var-get next-pool-id)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

(define-read-only (get-min-payout-threshold)
    (var-get min-payout-threshold)
)

(define-read-only (is-emergency-paused)
    (var-get emergency-pause)
)

(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
