;; ===========================================
;; SIMPLE ELDERLY CHECK-IN SYSTEM
;; ===========================================
;; A daily wellness verification system for seniors with family notifications
;; and emergency contact alerts.

;; ===========================================
;; CONSTANTS AND ERROR CODES
;; ===========================================

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-invalid-senior (err u102))
(define-constant err-invalid-contact (err u103))
(define-constant err-already-checked-in (err u104))
(define-constant err-check-in-expired (err u105))
(define-constant err-senior-not-found (err u106))
(define-constant err-contact-not-found (err u107))
(define-constant err-invalid-threshold (err u108))

;; Check-in validity period (24 hours in blocks, assuming 10-minute blocks)
(define-constant check-in-validity-period u144)
;; Emergency threshold (36 hours in blocks)
(define-constant emergency-threshold u216)

;; ===========================================
;; DATA STRUCTURES
;; ===========================================

;; Senior profile structure
(define-map seniors
    { senior-id: principal }
    {
        name: (string-ascii 50),
        registered-at: uint,
        is-active: bool,
        emergency-threshold-hours: uint,
        last-check-in: (optional uint),
        consecutive-missed-days: uint
    }
)

;; Emergency contacts for each senior
(define-map emergency-contacts
    { senior-id: principal, contact-id: principal }
    {
        name: (string-ascii 50),
        relationship: (string-ascii 30),
        notification-enabled: bool,
        added-at: uint
    }
)

;; Daily check-in records
(define-map daily-check-ins
    { senior-id: principal, check-in-date: uint }
    {
        check-in-time: uint,
        wellness-status: (string-ascii 20),
        notes: (optional (string-ascii 200)),
        location-verified: bool
    }
)

;; Emergency alerts
(define-map emergency-alerts
    { alert-id: uint }
    {
        senior-id: principal,
        alert-type: (string-ascii 20),
        created-at: uint,
        resolved-at: (optional uint),
        resolved-by: (optional principal),
        notes: (optional (string-ascii 300))
    }
)

;; Global state
(define-data-var next-alert-id uint u1)
(define-data-var total-seniors uint u0)
(define-data-var total-alerts uint u0)

;; ===========================================
;; HELPER FUNCTIONS
;; ===========================================

;; Get current date (blocks since deployment divided by blocks per day)
(define-private (get-current-date)
    (/ stacks-block-height check-in-validity-period)
)

;; Check if a senior is registered
(define-private (is-senior-registered (senior-id principal))
    (is-some (map-get? seniors { senior-id: senior-id }))
)

;; Check if a contact is authorized for a senior
(define-private (is-authorized-contact (senior-id principal) (contact-id principal))
    (or
        (is-eq contact-id senior-id)
        (is-some (map-get? emergency-contacts { senior-id: senior-id, contact-id: contact-id }))
    )
)

;; Calculate hours since last check-in
(define-private (hours-since-last-checkin (last-checkin uint))
    (let ((current-block stacks-block-height)
          (blocks-diff (- current-block last-checkin)))
        ;; Convert blocks to hours (assuming 10-minute blocks = 6 blocks per hour)
        (/ blocks-diff u6))
)

;; ===========================================
;; SENIOR REGISTRATION FUNCTIONS
;; ===========================================

;; Register a new senior in the system
(define-public (register-senior
    (senior-id principal)
    (name (string-ascii 50))
    (emergency-threshold-hours uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (is-senior-registered senior-id)) err-invalid-senior)
        (asserts! (and (>= emergency-threshold-hours u12) (<= emergency-threshold-hours u168)) err-invalid-threshold)

        (map-set seniors
            { senior-id: senior-id }
            {
                name: name,
                registered-at: stacks-block-height,
                is-active: true,
                emergency-threshold-hours: emergency-threshold-hours,
                last-check-in: none,
                consecutive-missed-days: u0
            }
        )

        (var-set total-seniors (+ (var-get total-seniors) u1))
        (ok senior-id)
    )
)

;; Add emergency contact for a senior
(define-public (add-emergency-contact
    (senior-id principal)
    (contact-id principal)
    (name (string-ascii 50))
    (relationship (string-ascii 30)))
    (begin
        (asserts! (is-senior-registered senior-id) err-senior-not-found)
        (asserts! (or (is-eq tx-sender senior-id) (is-eq tx-sender contract-owner)) err-not-authorized)

        (map-set emergency-contacts
            { senior-id: senior-id, contact-id: contact-id }
            {
                name: name,
                relationship: relationship,
                notification-enabled: true,
                added-at: stacks-block-height
            }
        )
        (ok contact-id)
    )
)

;; ===========================================
;; CHECK-IN FUNCTIONS
;; ===========================================

;; Daily wellness check-in
(define-public (daily-check-in
    (senior-id principal)
    (wellness-status (string-ascii 20))
    (notes (optional (string-ascii 200))))
    (let (
        (current-date (get-current-date))
        (senior-data (unwrap! (map-get? seniors { senior-id: senior-id }) err-senior-not-found))
        (existing-checkin (map-get? daily-check-ins { senior-id: senior-id, check-in-date: current-date }))
    )
        (asserts! (is-eq tx-sender senior-id) err-not-authorized)
        (asserts! (get is-active senior-data) err-invalid-senior)
        (asserts! (is-none existing-checkin) err-already-checked-in)

        ;; Record the check-in
        (map-set daily-check-ins
            { senior-id: senior-id, check-in-date: current-date }
            {
                check-in-time: stacks-block-height,
                wellness-status: wellness-status,
                notes: notes,
                location-verified: true
            }
        )

        ;; Update senior's last check-in and reset missed days
        (map-set seniors
            { senior-id: senior-id }
            (merge senior-data {
                last-check-in: (some stacks-block-height),
                consecutive-missed-days: u0
            })
        )

        (ok true)
    )
)

;; Emergency check-in by authorized contact
(define-public (emergency-check-in
    (senior-id principal)
    (contact-id principal)
    (wellness-status (string-ascii 20))
    (notes (optional (string-ascii 200))))
    (let (
        (current-date (get-current-date))
        (senior-data (unwrap! (map-get? seniors { senior-id: senior-id }) err-senior-not-found))
    )
        (asserts! (is-authorized-contact senior-id contact-id) err-not-authorized)
        (asserts! (get is-active senior-data) err-invalid-senior)

        ;; Record the emergency check-in
        (map-set daily-check-ins
            { senior-id: senior-id, check-in-date: current-date }
            {
                check-in-time: stacks-block-height,
                wellness-status: wellness-status,
                notes: notes,
                location-verified: false
            }
        )

        ;; Update senior's last check-in
        (map-set seniors
            { senior-id: senior-id }
            (merge senior-data {
                last-check-in: (some stacks-block-height),
                consecutive-missed-days: u0
            })
        )

        (ok true)
    )
)

;; ===========================================
;; EMERGENCY ALERT FUNCTIONS
;; ===========================================

;; Create emergency alert (called by system or authorized contacts)
(define-public (create-emergency-alert
    (senior-id principal)
    (alert-type (string-ascii 20))
    (notes (optional (string-ascii 300))))
    (let (
        (alert-id (var-get next-alert-id))
        (senior-data (unwrap! (map-get? seniors { senior-id: senior-id }) err-senior-not-found))
    )
        (asserts! (is-authorized-contact senior-id tx-sender) err-not-authorized)
        (asserts! (get is-active senior-data) err-invalid-senior)

        (map-set emergency-alerts
            { alert-id: alert-id }
            {
                senior-id: senior-id,
                alert-type: alert-type,
                created-at: stacks-block-height,
                resolved-at: none,
                resolved-by: none,
                notes: notes
            }
        )

        (var-set next-alert-id (+ alert-id u1))
        (var-set total-alerts (+ (var-get total-alerts) u1))
        (ok alert-id)
    )
)

;; Resolve emergency alert
(define-public (resolve-emergency-alert
    (alert-id uint)
    (resolution-notes (optional (string-ascii 300))))
    (let (
        (alert-data (unwrap! (map-get? emergency-alerts { alert-id: alert-id }) err-contact-not-found))
        (senior-id (get senior-id alert-data))
    )
        (asserts! (is-authorized-contact senior-id tx-sender) err-not-authorized)
        (asserts! (is-none (get resolved-at alert-data)) err-invalid-contact)

        (map-set emergency-alerts
            { alert-id: alert-id }
            (merge alert-data {
                resolved-at: (some stacks-block-height),
                resolved-by: (some tx-sender),
                notes: resolution-notes
            })
        )

        (ok true)
    )
)

;; ===========================================
;; QUERY FUNCTIONS
;; ===========================================

;; Get senior profile
(define-read-only (get-senior-profile (senior-id principal))
    (map-get? seniors { senior-id: senior-id })
)

;; Get check-in status for today
(define-read-only (get-todays-checkin (senior-id principal))
    (let ((current-date (get-current-date)))
        (map-get? daily-check-ins { senior-id: senior-id, check-in-date: current-date })
    )
)

;; Get emergency contacts for a senior
(define-read-only (get-emergency-contact (senior-id principal) (contact-id principal))
    (map-get? emergency-contacts { senior-id: senior-id, contact-id: contact-id })
)

;; Check if senior needs emergency alert
(define-read-only (needs-emergency-alert (senior-id principal))
    (let (
        (senior-data (unwrap! (map-get? seniors { senior-id: senior-id }) (ok false)))
        (last-checkin (get last-check-in senior-data))
        (threshold-hours (get emergency-threshold-hours senior-data))
    )
        (match last-checkin
            some-checkin
                (let ((hours-since (hours-since-last-checkin some-checkin)))
                    (ok (>= hours-since threshold-hours)))
            (ok true) ;; Never checked in
        )
    )
)

;; Get active emergency alerts for a senior
(define-read-only (get-emergency-alert (alert-id uint))
    (map-get? emergency-alerts { alert-id: alert-id })
)

;; Get system statistics
(define-read-only (get-system-stats)
    {
        total-seniors: (var-get total-seniors),
        total-alerts: (var-get total-alerts),
        current-block: stacks-block-height,
        current-date: (get-current-date)
    }
)

;; ===========================================
;; ADMIN FUNCTIONS
;; ===========================================

;; Update senior status
(define-public (update-senior-status (senior-id principal) (is-active bool))
    (let ((senior-data (unwrap! (map-get? seniors { senior-id: senior-id }) err-senior-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)

        (map-set seniors
            { senior-id: senior-id }
            (merge senior-data { is-active: is-active })
        )
        (ok is-active)
    )
)

;; Update emergency threshold
(define-public (update-emergency-threshold (senior-id principal) (threshold-hours uint))
    (let ((senior-data (unwrap! (map-get? seniors { senior-id: senior-id }) err-senior-not-found)))
        (asserts! (or (is-eq tx-sender senior-id) (is-eq tx-sender contract-owner)) err-not-authorized)
        (asserts! (and (>= threshold-hours u12) (<= threshold-hours u168)) err-invalid-threshold)

        (map-set seniors
            { senior-id: senior-id }
            (merge senior-data { emergency-threshold-hours: threshold-hours })
        )
        (ok threshold-hours)
    )
)

;; Toggle contact notifications
(define-public (toggle-contact-notifications
    (senior-id principal)
    (contact-id principal)
    (enabled bool))
    (let (
        (contact-data (unwrap! (map-get? emergency-contacts
            { senior-id: senior-id, contact-id: contact-id }) err-contact-not-found))
    )
        (asserts! (or (is-eq tx-sender senior-id) (is-eq tx-sender contact-id)) err-not-authorized)

        (map-set emergency-contacts
            { senior-id: senior-id, contact-id: contact-id }
            (merge contact-data { notification-enabled: enabled })
        )
        (ok enabled)
    )
)
