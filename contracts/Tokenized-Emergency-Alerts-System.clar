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

(define-public (register-user (area-code (string-ascii 10)))
    (begin
        (asserts! (validate-area-code area-code) err-invalid-area)
        (asserts! (is-none (get-user-status tx-sender)) err-already-verified)
        (map-set VerifiedUsers tx-sender {
            is-verified: true,
            area-code: area-code,
            last-alert-check: burn-block-height,
        })
        (ok true)
    )
)

(define-public (update-user-area (new-area-code (string-ascii 10)))
    (begin
        (asserts! (validate-area-code new-area-code) err-invalid-area)
        (asserts! (is-some (get-user-status tx-sender)) err-unauthorized)
        (map-set VerifiedUsers tx-sender {
            is-verified: true,
            area-code: new-area-code,
            last-alert-check: burn-block-height,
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
        (ok alert-id)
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
