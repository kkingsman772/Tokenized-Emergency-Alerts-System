;; Tokenized Emergency Alerts System
;; Version: 1.0.0

;; Constants
(define-constant contract-owner tx-sender)
(define-constant alert-expiry u144) ;; ~24 hours in blocks
(define-constant max-severity u5)
(define-constant err-unauthorized (err u100))
(define-constant err-invalid-severity (err u101))
(define-constant err-invalid-area (err u102))
(define-constant err-alert-not-found (err u103))
(define-constant err-already-verified (err u104))

;; Data Variables
(define-data-var alert-counter uint u0)
(define-data-var admin-count uint u1)

;; Data Maps
(define-map Alerts
    uint
    {
        alert-id: uint,
        message: (string-ascii 256),
        severity: uint,
        area-code: (string-ascii 10),
        timestamp: uint,
        expiry: uint,
        issuer: principal,
    }
)

(define-map VerifiedUsers
    principal
    {
        is-verified: bool,
        area-code: (string-ascii 10),
        last-alert-check: uint,
        latitude: int,
        longitude: int,
    }
)

(define-map Administrators
    principal
    bool
)

;; Initialize contract owner as admin
(map-insert Administrators contract-owner true)

;; Read-only functions
(define-read-only (get-alert (alert-id uint))
    (map-get? Alerts alert-id)
)

(define-read-only (get-user-status (user principal))
    (map-get? VerifiedUsers user)
)

(define-read-only (is-admin (address principal))
    (default-to false (map-get? Administrators address))
)

(define-read-only (get-current-alert-count)
    (var-get alert-counter)
)

;; Private functions
(define-private (validate-severity (severity uint))
    (and (>= severity u1) (<= severity max-severity))
)

(define-private (validate-area-code (area-code (string-ascii 10)))
    (and
        (>= (len area-code) u2)
        (<= (len area-code) u10)
    )
)

(define-private (is-alert-active (alert-id uint))
    (match (map-get? Alerts alert-id)
        alert-data (let ((current-height burn-block-height))
            (<= current-height (get expiry alert-data))
        )
        false
    )
)

;; Public functions
(define-public (add-administrator (new-admin principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (asserts! (not (is-admin new-admin)) err-already-verified)
        (map-set Administrators new-admin true)
        (var-set admin-count (+ (var-get admin-count) u1))
        (ok true)
    )
)

(define-public (remove-administrator (admin principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (asserts! (not (is-eq admin contract-owner)) err-unauthorized)
        (asserts! (is-admin admin) err-unauthorized)
        (map-delete Administrators admin)
        (var-set admin-count (- (var-get admin-count) u1))
        (ok true)
    )
)

(define-public (register-user
        (area-code (string-ascii 10))
        (latitude int)
        (longitude int)
    )
    (begin
        (asserts! (validate-area-code area-code) err-invalid-area)
        (asserts! (is-none (get-user-status tx-sender)) err-already-verified)
        (asserts! (and (>= latitude (- 9000)) (<= latitude 9000))
            err-invalid-area
        )
        (asserts! (and (>= longitude (- 18000)) (<= longitude 18000))
            err-invalid-area
        )
        (map-set VerifiedUsers tx-sender {
            is-verified: true,
            area-code: area-code,
            last-alert-check: burn-block-height,
            latitude: latitude,
            longitude: longitude,
        })
        (ok true)
    )
)

(define-public (update-user-location
        (new-area-code (string-ascii 10))
        (new-latitude int)
        (new-longitude int)
    )
    (begin
        (asserts! (validate-area-code new-area-code) err-invalid-area)
        (asserts! (is-some (get-user-status tx-sender)) err-unauthorized)
        (asserts! (and (>= new-latitude (- 9000)) (<= new-latitude 9000))
            err-invalid-area
        )
        (asserts! (and (>= new-longitude (- 18000)) (<= new-longitude 18000))
            err-invalid-area
        )
        (map-set VerifiedUsers tx-sender {
            is-verified: true,
            area-code: new-area-code,
            last-alert-check: burn-block-height,
            latitude: new-latitude,
            longitude: new-longitude,
        })
        (ok true)
    )
)

(define-public (issue-alert
        (message (string-ascii 256))
        (severity uint)
        (area-code (string-ascii 10))
    )
    (let (
            (alert-id (+ (var-get alert-counter) u1))
            (current-height burn-block-height)
            (expiry-height (+ current-height alert-expiry))
        )
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (validate-severity severity) err-invalid-severity)
        (asserts! (validate-area-code area-code) err-invalid-area)
        (map-set Alerts alert-id {
            alert-id: alert-id,
            message: message,
            severity: severity,
            area-code: area-code,
            timestamp: current-height,
            expiry: expiry-height,
            issuer: tx-sender,
        })
        (var-set alert-counter alert-id)
        (if (>= severity u3)
            (begin
                (try! (add-alert-to-priority-queue alert-id))
                (ok alert-id)
            )
            (ok alert-id)
        )
    )
)

(define-public (cancel-alert (alert-id uint))
    (let ((alert (unwrap! (map-get? Alerts alert-id) err-alert-not-found)))
        (asserts!
            (or (is-eq tx-sender (get issuer alert)) (is-eq tx-sender contract-owner))
            err-unauthorized
        )
        (map-delete Alerts alert-id)
        (ok true)
    )
)
(define-constant err-insufficient-balance (err u200))
(define-constant err-not-subscribed (err u201))
(define-constant err-already-acknowledged (err u202))
(define-constant subscription-fee u1000)
(define-constant base-reward u100)
(define-constant max-inbox-size u50)

(define-data-var total-tokens uint u1000000)

(define-map UserBalances
    principal
    uint
)

(define-map Subscriptions
    principal
    {
        min-severity: uint,
        max-severity: uint,
        subscribed-areas: (list 10 (string-ascii 10)),
        subscription-expiry: uint,
    }
)

(define-map AlertAcknowledgments
    {
        alert-id: uint,
        user: principal,
    }
    {
        acknowledged-at: uint,
        reward-claimed: bool,
    }
)

(define-map UserAlertInbox
    principal
    (list 50 uint)
)

(define-read-only (get-user-alert-inbox (user principal))
    (match (map-get? UserAlertInbox user)
        inbox
        inbox (list)
    )
)

(define-private (record-user-alert
        (user principal)
        (alert-id uint)
    )
    (match (map-get? UserAlertInbox user)
        existing-inbox (match (as-max-len? (append existing-inbox alert-id) u50)
            updated-inbox (begin
                (map-set UserAlertInbox user updated-inbox)
                true
            )
            true
        )
        (begin
            (map-set UserAlertInbox user (list alert-id))
            true
        )
    )
)

(define-read-only (get-user-balance (user principal))
    (default-to u0 (map-get? UserBalances user))
)

(define-read-only (get-subscription (user principal))
    (map-get? Subscriptions user)
)

(define-read-only (calculate-reward (severity uint))
    (* base-reward severity)
)

(define-public (subscribe-to-alerts
        (min-sev uint)
        (max-sev uint)
        (areas (list 10 (string-ascii 10)))
    )
    (let ((user-balance (get-user-balance tx-sender)))
        (asserts! (>= user-balance subscription-fee) err-insufficient-balance)
        (asserts! (and (>= min-sev u1) (<= max-sev u5)) err-invalid-severity)
        (asserts! (<= min-sev max-sev) err-invalid-severity)
        (map-set UserBalances tx-sender (- user-balance subscription-fee))
        (map-set Subscriptions tx-sender {
            min-severity: min-sev,
            max-severity: max-sev,
            subscribed-areas: areas,
            subscription-expiry: (+ burn-block-height u1008),
        })
        (ok true)
    )
)

(define-public (acknowledge-alert (alert-id uint))
    (let (
            (alert (unwrap! (get-alert alert-id) err-alert-not-found))
            (subscription (unwrap! (get-subscription tx-sender) err-not-subscribed))
            (ack-key {
                alert-id: alert-id,
                user: tx-sender,
            })
        )
        (asserts! (is-none (map-get? AlertAcknowledgments ack-key))
            err-already-acknowledged
        )
        (asserts! (>= (get severity alert) (get min-severity subscription))
            err-unauthorized
        )
        (asserts! (<= (get severity alert) (get max-severity subscription))
            err-unauthorized
        )
        (let ((reward (calculate-reward (get severity alert))))
            (map-set AlertAcknowledgments ack-key {
                acknowledged-at: burn-block-height,
                reward-claimed: false,
            })
            (map-set UserBalances tx-sender
                (+ (get-user-balance tx-sender) reward)
            )
            (if (is-some (get-priority-queue-entry alert-id))
                (begin
                    (try! (update-acknowledgment-metrics alert-id))
                    (record-user-alert tx-sender alert-id)
                    (ok reward)
                )
                (begin
                    (record-user-alert tx-sender alert-id)
                    (ok reward)
                )
            )
        )
    )
)

(define-public (mint-tokens
        (recipient principal)
        (amount uint)
    )
    (begin
        (asserts! (is-admin tx-sender) err-unauthorized)
        (map-set UserBalances recipient (+ (get-user-balance recipient) amount))
        (var-set total-tokens (+ (var-get total-tokens) amount))
        (ok true)
    )
)
(define-constant err-alert-already-verified (err u300))
(define-constant err-insufficient-verifications (err u301))
(define-constant err-already-voted (err u302))
(define-constant verification-threshold u2)
(define-constant high-severity-threshold u4)

(define-data-var pending-alert-counter uint u0)

(define-map PendingAlerts
    uint
    {
        alert-id: uint,
        message: (string-ascii 256),
        severity: uint,
        area-code: (string-ascii 10),
        timestamp: uint,
        issuer: principal,
        verification-count: uint,
        is-verified: bool,
    }
)

(define-map AlertVerifications
    {
        pending-id: uint,
        verifier: principal,
    }
    {
        vote: bool,
        timestamp: uint,
    }
)

(define-map VerificationHistory
    uint
    (list 10 principal)
)

(define-read-only (get-pending-alert (pending-id uint))
    (map-get? PendingAlerts pending-id)
)

(define-read-only (get-verification-status
        (pending-id uint)
        (verifier principal)
    )
    (map-get? AlertVerifications {
        pending-id: pending-id,
        verifier: verifier,
    })
)

(define-read-only (requires-verification (severity uint))
    (>= severity high-severity-threshold)
)

(define-public (submit-alert-for-verification
        (message (string-ascii 256))
        (severity uint)
        (area-code (string-ascii 10))
    )
    (let ((pending-id (+ (var-get pending-alert-counter) u1)))
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (and (>= severity u1) (<= severity u5)) err-invalid-severity)
        (map-set PendingAlerts pending-id {
            alert-id: pending-id,
            message: message,
            severity: severity,
            area-code: area-code,
            timestamp: burn-block-height,
            issuer: tx-sender,
            verification-count: u0,
            is-verified: false,
        })
        (var-set pending-alert-counter pending-id)
        (if (requires-verification severity)
            (ok pending-id)
            (finalize-alert pending-id)
        )
    )
)

(define-public (verify-pending-alert
        (pending-id uint)
        (approve bool)
    )
    (let (
            (pending-alert (unwrap! (get-pending-alert pending-id) err-alert-not-found))
            (verification-key {
                pending-id: pending-id,
                verifier: tx-sender,
            })
        )
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (not (get is-verified pending-alert))
            err-alert-already-verified
        )
        (asserts! (is-none (get-verification-status pending-id tx-sender))
            err-already-voted
        )
        (map-set AlertVerifications verification-key {
            vote: approve,
            timestamp: burn-block-height,
        })
        (if approve
            (let ((new-count (+ (get verification-count pending-alert) u1)))
                (map-set PendingAlerts pending-id
                    (merge pending-alert { verification-count: new-count })
                )
                (if (>= new-count verification-threshold)
                    (finalize-alert pending-id)
                    (ok pending-id)
                )
            )
            (ok pending-id)
        )
    )
)

(define-private (finalize-alert (pending-id uint))
    (let ((pending-alert (unwrap! (get-pending-alert pending-id) err-alert-not-found)))
        (map-set PendingAlerts pending-id
            (merge pending-alert { is-verified: true })
        )
        (issue-alert (get message pending-alert) (get severity pending-alert)
            (get area-code pending-alert)
        )
    )
)

(define-public (reject-pending-alert (pending-id uint))
    (let ((pending-alert (unwrap! (get-pending-alert pending-id) err-alert-not-found)))
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (not (get is-verified pending-alert))
            err-alert-already-verified
        )
        (map-delete PendingAlerts pending-id)
        (ok true)
    )
)

(define-constant err-already-escalated (err u400))
(define-constant err-no-escalation-needed (err u401))
(define-constant escalation-threshold-blocks u72)
(define-constant min-acknowledgment-rate u20)

(define-data-var escalated-alert-counter uint u0)

(define-map AlertPriorityQueue
    uint
    {
        alert-id: uint,
        original-severity: uint,
        current-priority: uint,
        escalation-count: uint,
        last-escalation: uint,
        response-deadline: uint,
        acknowledgment-count: uint,
        target-ack-count: uint,
    }
)

(define-map AlertResponseMetrics
    uint
    {
        initial-response-time: uint,
        acknowledgment-rate: uint,
        escalation-history: (list 5 uint),
    }
)

(define-read-only (get-priority-queue-entry (alert-id uint))
    (map-get? AlertPriorityQueue alert-id)
)

(define-read-only (get-response-metrics (alert-id uint))
    (map-get? AlertResponseMetrics alert-id)
)

(define-read-only (calculate-priority-score
        (severity uint)
        (escalation-count uint)
        (response-time uint)
    )
    (+ (* severity u10) (* escalation-count u5) (/ u1000 (+ response-time u1)))
)

(define-read-only (needs-escalation (alert-id uint))
    (match (get-priority-queue-entry alert-id)
        queue-entry (let (
                (current-block burn-block-height)
                (deadline (get response-deadline queue-entry))
                (target-count (get target-ack-count queue-entry))
                (ack-count (get acknowledgment-count queue-entry))
                (ack-rate (if (> target-count u0)
                    (/ (* ack-count u100) target-count)
                    u0
                ))
            )
            (and
                (> current-block deadline)
                (< ack-rate min-acknowledgment-rate)
                (< (get escalation-count queue-entry) u3)
                (is-alert-active alert-id)
            )
        )
        false
    )
)

(define-public (add-alert-to-priority-queue (alert-id uint))
    (let (
            (alert (unwrap! (get-alert alert-id) err-alert-not-found))
            (target-acks (if (>= (get severity alert) u4)
                u10
                u5
            ))
        )
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (is-none (get-priority-queue-entry alert-id))
            err-already-escalated
        )
        (map-set AlertPriorityQueue alert-id {
            alert-id: alert-id,
            original-severity: (get severity alert),
            current-priority: (* (get severity alert) u10),
            escalation-count: u0,
            last-escalation: burn-block-height,
            response-deadline: (+ burn-block-height escalation-threshold-blocks),
            acknowledgment-count: u0,
            target-ack-count: target-acks,
        })
        (map-set AlertResponseMetrics alert-id {
            initial-response-time: u0,
            acknowledgment-rate: u0,
            escalation-history: (list),
        })
        (ok true)
    )
)

(define-public (escalate-alert (alert-id uint))
    (let (
            (queue-entry (unwrap! (get-priority-queue-entry alert-id) err-alert-not-found))
            (metrics (unwrap! (get-response-metrics alert-id) err-alert-not-found))
        )
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (needs-escalation alert-id) err-no-escalation-needed)
        (let (
                (new-escalation-count (+ (get escalation-count queue-entry) u1))
                (new-priority (+ (get current-priority queue-entry) u25))
                (new-deadline (+ burn-block-height escalation-threshold-blocks))
                (updated-history (unwrap!
                    (as-max-len?
                        (append (get escalation-history metrics)
                            burn-block-height
                        )
                        u5
                    )
                    err-no-escalation-needed
                ))
            )
            (map-set AlertPriorityQueue alert-id
                (merge queue-entry {
                    current-priority: new-priority,
                    escalation-count: new-escalation-count,
                    last-escalation: burn-block-height,
                    response-deadline: new-deadline,
                })
            )
            (map-set AlertResponseMetrics alert-id
                (merge metrics { escalation-history: updated-history })
            )
            (var-set escalated-alert-counter
                (+ (var-get escalated-alert-counter) u1)
            )
            (ok new-priority)
        )
    )
)

(define-public (update-acknowledgment-metrics (alert-id uint))
    (let (
            (queue-entry (unwrap! (get-priority-queue-entry alert-id) err-alert-not-found))
            (metrics (unwrap! (get-response-metrics alert-id) err-alert-not-found))
        )
        (asserts! (is-some (get-user-status tx-sender)) err-unauthorized)
        (let (
                (new-ack-count (+ (get acknowledgment-count queue-entry) u1))
                (target-count (get target-ack-count queue-entry))
                (new-ack-rate (if (> target-count u0)
                    (/ (* new-ack-count u100) target-count)
                    u0
                ))
                (response-time (- burn-block-height (get last-escalation queue-entry)))
            )
            (map-set AlertPriorityQueue alert-id
                (merge queue-entry { acknowledgment-count: new-ack-count })
            )
            (map-set AlertResponseMetrics alert-id
                (merge metrics {
                    initial-response-time: (if (is-eq (get initial-response-time metrics) u0)
                        response-time
                        (get initial-response-time metrics)
                    ),
                    acknowledgment-rate: new-ack-rate,
                })
            )
            (ok new-ack-rate)
        )
    )
)

(define-public (check-and-escalate-alert (alert-id uint))
    (begin
        (asserts! (is-admin tx-sender) err-unauthorized)
        (if (needs-escalation alert-id)
            (escalate-alert alert-id)
            (ok u0)
        )
    )
)

(define-read-only (get-escalation-status (alert-id uint))
    (match (get-priority-queue-entry alert-id)
        queue-entry (some {
            escalation-count: (get escalation-count queue-entry),
            current-priority: (get current-priority queue-entry),
            acknowledgment-rate: (let (
                    (target-count (get target-ack-count queue-entry))
                    (ack-count (get acknowledgment-count queue-entry))
                )
                (if (> target-count u0)
                    (/ (* ack-count u100) target-count)
                    u0
                )
            ),
            needs-escalation: (needs-escalation alert-id),
        })
        none
    )
)

(define-constant err-invalid-coordinates (err u500))
(define-constant err-invalid-radius (err u501))
(define-constant max-radius-km u1000)

(define-data-var geo-alert-counter uint u0)

(define-map GeographicAlerts
    uint
    {
        alert-id: uint,
        center-latitude: int,
        center-longitude: int,
        radius-km: uint,
        target-users: uint,
        reached-users: uint,
    }
)

(define-map UserAlertDelivery
    {
        user: principal,
        alert-id: uint,
    }
    {
        delivered: bool,
        delivery-timestamp: uint,
        within-radius: bool,
    }
)

(define-read-only (get-geographic-alert (alert-id uint))
    (map-get? GeographicAlerts alert-id)
)

(define-read-only (calculate-distance-squared
        (lat1 int)
        (lon1 int)
        (lat2 int)
        (lon2 int)
    )
    (let (
            (lat-diff (- lat1 lat2))
            (lon-diff (- lon1 lon2))
        )
        (+ (* lat-diff lat-diff) (* lon-diff lon-diff))
    )
)

(define-read-only (is-within-radius
        (user-lat int)
        (user-lon int)
        (center-lat int)
        (center-lon int)
        (radius-km uint)
    )
    (let (
            (distance-squared (calculate-distance-squared user-lat user-lon center-lat center-lon))
            (radius-int (to-int radius-km))
            (radius-squared (* radius-int radius-int))
        )
        (<= distance-squared radius-squared)
    )
)

(define-read-only (get-user-delivery-status
        (user principal)
        (alert-id uint)
    )
    (map-get? UserAlertDelivery {
        user: user,
        alert-id: alert-id,
    })
)

(define-public (issue-geographic-alert
        (message (string-ascii 256))
        (severity uint)
        (area-code (string-ascii 10))
        (center-latitude int)
        (center-longitude int)
        (radius-km uint)
    )
    (let (
            (alert-id (+ (var-get alert-counter) u1))
            (geo-id (+ (var-get geo-alert-counter) u1))
        )
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (validate-severity severity) err-invalid-severity)
        (asserts! (validate-area-code area-code) err-invalid-area)
        (asserts! (and (>= center-latitude (- 9000)) (<= center-latitude 9000))
            err-invalid-coordinates
        )
        (asserts!
            (and (>= center-longitude (- 18000)) (<= center-longitude 18000))
            err-invalid-coordinates
        )
        (asserts! (and (> radius-km u0) (<= radius-km max-radius-km))
            err-invalid-radius
        )
        (try! (issue-alert message severity area-code))
        (map-set GeographicAlerts alert-id {
            alert-id: alert-id,
            center-latitude: center-latitude,
            center-longitude: center-longitude,
            radius-km: radius-km,
            target-users: u0,
            reached-users: u0,
        })
        (var-set geo-alert-counter geo-id)
        (ok alert-id)
    )
)

(define-public (check-user-in-alert-radius
        (user principal)
        (alert-id uint)
    )
    (let (
            (user-data (unwrap! (get-user-status user) err-unauthorized))
            (geo-alert (unwrap! (get-geographic-alert alert-id) err-alert-not-found))
            (delivery-key {
                user: user,
                alert-id: alert-id,
            })
        )
        (asserts! (is-admin tx-sender) err-unauthorized)
        (let ((within-radius (is-within-radius (get latitude user-data) (get longitude user-data)
                (get center-latitude geo-alert)
                (get center-longitude geo-alert) (get radius-km geo-alert)
            )))
            (map-set UserAlertDelivery delivery-key {
                delivered: within-radius,
                delivery-timestamp: burn-block-height,
                within-radius: within-radius,
            })
            (if within-radius
                (begin
                    (record-user-alert user alert-id)
                    (map-set GeographicAlerts alert-id
                        (merge geo-alert { reached-users: (+ (get reached-users geo-alert) u1) })
                    )
                    (ok within-radius)
                )
                (ok within-radius)
            )
        )
    )
)

(define-read-only (get-alerts-in-radius
        (user principal)
        (radius-km uint)
    )
    (match (get-user-status user)
        user-data (some {
            latitude: (get latitude user-data),
            longitude: (get longitude user-data),
            active-alerts: (var-get alert-counter),
        })
        none
    )
)

(define-public (broadcast-to-radius
        (alert-id uint)
        (users (list 50 principal))
    )
    (begin
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (is-some (get-geographic-alert alert-id)) err-alert-not-found)
        (ok (map check-user-for-alert-delivery users))
    )
)

(define-private (check-user-for-alert-delivery (user principal))
    (match (get-geographic-alert (var-get alert-counter))
        geo-alert (check-user-in-alert-radius user (get alert-id geo-alert))
        (ok false)
    )
)

(define-read-only (get-geographic-alert-stats (alert-id uint))
    (match (get-geographic-alert alert-id)
        geo-alert (some {
            center-location: {
                latitude: (get center-latitude geo-alert),
                longitude: (get center-longitude geo-alert),
            },
            coverage: {
                radius-km: (get radius-km geo-alert),
                target-users: (get target-users geo-alert),
                reached-users: (get reached-users geo-alert),
            },
            effectiveness: (if (> (get target-users geo-alert) u0)
                (/ (* (get reached-users geo-alert) u100)
                    (get target-users geo-alert)
                )
                u0
            ),
        })
        none
    )
)

(define-constant err-invalid-schedule-time (err u600))
(define-constant err-schedule-not-found (err u601))
(define-constant err-schedule-already-executed (err u602))
(define-constant err-schedule-too-early (err u603))
(define-constant max-future-blocks u52560)

(define-data-var scheduled-alert-counter uint u0)

(define-map ScheduledAlerts
    uint
    {
        schedule-id: uint,
        message: (string-ascii 256),
        severity: uint,
        area-code: (string-ascii 10),
        scheduled-block: uint,
        created-at: uint,
        created-by: principal,
        is-executed: bool,
        is-recurring: bool,
        recurrence-interval: uint,
        execution-count: uint,
    }
)

(define-map ScheduleExecutionHistory
    uint
    (list 10 uint)
)

(define-read-only (get-scheduled-alert (schedule-id uint))
    (map-get? ScheduledAlerts schedule-id)
)

(define-read-only (get-schedule-execution-history (schedule-id uint))
    (default-to (list) (map-get? ScheduleExecutionHistory schedule-id))
)

(define-read-only (is-schedule-ready (schedule-id uint))
    (match (get-scheduled-alert schedule-id)
        schedule-data (and
            (not (get is-executed schedule-data))
            (>= burn-block-height (get scheduled-block schedule-data))
        )
        false
    )
)

(define-read-only (get-active-schedules-count)
    (var-get scheduled-alert-counter)
)

(define-public (schedule-alert
        (message (string-ascii 256))
        (severity uint)
        (area-code (string-ascii 10))
        (scheduled-block uint)
        (is-recurring bool)
        (recurrence-interval uint)
    )
    (let (
            (schedule-id (+ (var-get scheduled-alert-counter) u1))
            (current-block burn-block-height)
        )
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (validate-severity severity) err-invalid-severity)
        (asserts! (validate-area-code area-code) err-invalid-area)
        (asserts! (> scheduled-block current-block) err-invalid-schedule-time)
        (asserts! (<= (- scheduled-block current-block) max-future-blocks)
            err-invalid-schedule-time
        )
        (asserts! (or (not is-recurring) (> recurrence-interval u0))
            err-invalid-schedule-time
        )
        (map-set ScheduledAlerts schedule-id {
            schedule-id: schedule-id,
            message: message,
            severity: severity,
            area-code: area-code,
            scheduled-block: scheduled-block,
            created-at: current-block,
            created-by: tx-sender,
            is-executed: false,
            is-recurring: is-recurring,
            recurrence-interval: recurrence-interval,
            execution-count: u0,
        })
        (map-set ScheduleExecutionHistory schedule-id (list))
        (var-set scheduled-alert-counter schedule-id)
        (ok schedule-id)
    )
)

(define-public (execute-scheduled-alert (schedule-id uint))
    (let ((schedule-data (unwrap! (get-scheduled-alert schedule-id) err-schedule-not-found)))
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (not (get is-executed schedule-data))
            err-schedule-already-executed
        )
        (asserts! (>= burn-block-height (get scheduled-block schedule-data))
            err-schedule-too-early
        )
        (let (
                (alert-result (try! (issue-alert (get message schedule-data)
                    (get severity schedule-data)
                    (get area-code schedule-data)
                )))
                (new-execution-count (+ (get execution-count schedule-data) u1))
                (execution-history (get-schedule-execution-history schedule-id))
                (updated-history (unwrap!
                    (as-max-len? (append execution-history burn-block-height) u10)
                    err-schedule-not-found
                ))
            )
            (if (get is-recurring schedule-data)
                (let ((next-scheduled-block (+ burn-block-height (get recurrence-interval schedule-data))))
                    (map-set ScheduledAlerts schedule-id
                        (merge schedule-data {
                            scheduled-block: next-scheduled-block,
                            execution-count: new-execution-count,
                        })
                    )
                    (map-set ScheduleExecutionHistory schedule-id updated-history)
                    (ok alert-result)
                )
                (begin
                    (map-set ScheduledAlerts schedule-id
                        (merge schedule-data {
                            is-executed: true,
                            execution-count: new-execution-count,
                        })
                    )
                    (map-set ScheduleExecutionHistory schedule-id updated-history)
                    (ok alert-result)
                )
            )
        )
    )
)

(define-public (cancel-scheduled-alert (schedule-id uint))
    (let ((schedule-data (unwrap! (get-scheduled-alert schedule-id) err-schedule-not-found)))
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (not (get is-executed schedule-data))
            err-schedule-already-executed
        )
        (map-set ScheduledAlerts schedule-id
            (merge schedule-data { is-executed: true })
        )
        (ok true)
    )
)

(define-public (update-schedule-time
        (schedule-id uint)
        (new-scheduled-block uint)
    )
    (let (
            (schedule-data (unwrap! (get-scheduled-alert schedule-id) err-schedule-not-found))
            (current-block burn-block-height)
        )
        (asserts! (is-admin tx-sender) err-unauthorized)
        (asserts! (not (get is-executed schedule-data))
            err-schedule-already-executed
        )
        (asserts! (> new-scheduled-block current-block) err-invalid-schedule-time)
        (asserts! (<= (- new-scheduled-block current-block) max-future-blocks)
            err-invalid-schedule-time
        )
        (map-set ScheduledAlerts schedule-id
            (merge schedule-data { scheduled-block: new-scheduled-block })
        )
        (ok true)
    )
)

(define-read-only (get-schedule-details (schedule-id uint))
    (match (get-scheduled-alert schedule-id)
        schedule-data (some {
            schedule-info: {
                schedule-id: (get schedule-id schedule-data),
                message: (get message schedule-data),
                severity: (get severity schedule-data),
                scheduled-block: (get scheduled-block schedule-data),
            },
            status: {
                is-executed: (get is-executed schedule-data),
                is-ready: (is-schedule-ready schedule-id),
                execution-count: (get execution-count schedule-data),
            },
            recurrence: {
                is-recurring: (get is-recurring schedule-data),
                interval: (get recurrence-interval schedule-data),
            },
            metadata: {
                created-at: (get created-at schedule-data),
                created-by: (get created-by schedule-data),
            },
        })
        none
    )
)

(define-read-only (calculate-blocks-until-execution (schedule-id uint))
    (match (get-scheduled-alert schedule-id)
        schedule-data (let (
                (scheduled-block (get scheduled-block schedule-data))
                (current-block burn-block-height)
            )
            (if (>= current-block scheduled-block)
                u0
                (- scheduled-block current-block)
            )
        )
        u0
    )
)

(define-public (batch-execute-ready-schedules (schedule-ids (list 10 uint)))
    (begin
        (asserts! (is-admin tx-sender) err-unauthorized)
        (ok (map execute-if-ready schedule-ids))
    )
)

(define-private (execute-if-ready (schedule-id uint))
    (if (is-schedule-ready schedule-id)
        (execute-scheduled-alert schedule-id)
        (ok u0)
    )
)
