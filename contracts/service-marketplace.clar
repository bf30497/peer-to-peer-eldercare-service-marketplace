;; Service Marketplace Contract
;; Manages service bookings, payments, and escrow for eldercare services

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-insufficient-funds (err u203))
(define-constant err-invalid-status (err u204))
(define-constant err-booking-conflict (err u205))
(define-constant err-past-deadline (err u206))

;; Booking status constants
(define-constant status-pending u1)
(define-constant status-confirmed u2)
(define-constant status-in-progress u3)
(define-constant status-completed u4)
(define-constant status-cancelled u5)
(define-constant status-disputed u6)

;; Data Variables
(define-data-var next-booking-id uint u1)
(define-data-var total-bookings uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% platform fee
(define-data-var escrow-release-delay uint u144) ;; ~24 hours in blocks
(define-data-var dispute-window uint u1008) ;; ~7 days in blocks

;; Data Maps
(define-map service-bookings
    uint
    {
        client: principal,
        provider: principal,
        service-type: (string-ascii 50),
        scheduled-date: uint,
        duration-hours: uint,
        total-cost: uint,
        platform-fee: uint,
        provider-payout: uint,
        status: uint,
        created-date: uint,
        confirmation-deadline: uint,
        special-requirements: (optional (string-ascii 300)),
        emergency-booking: bool
    }
)

(define-map booking-payments
    uint
    {
        amount-escrowed: uint,
        escrow-release-date: uint,
        payment-released: bool,
        refund-amount: uint,
        payment-method: (string-ascii 20)
    }
)

(define-map service-agreements
    uint
    {
        care-plan: (optional (string-ascii 500)),
        medical-notes: (optional (string-ascii 300)),
        emergency-contacts: (list 2 { name: (string-ascii 50), phone: (string-ascii 20) }),
        accessibility-needs: (optional (string-ascii 200)),
        medication-schedule: (optional (string-ascii 400))
    }
)

(define-map booking-updates
    { booking-id: uint, update-sequence: uint }
    {
        update-type: (string-ascii 30),
        message: (string-ascii 200),
        timestamp: uint,
        sender: principal
    }
)

(define-map client-profiles
    principal
    {
        name: (string-ascii 100),
        age: uint,
        location: { latitude: int, longitude: int },
        care-needs: (list 5 (string-ascii 50)),
        emergency-contacts: (list 3 { name: (string-ascii 50), phone: (string-ascii 20), relationship: (string-ascii 30) }),
        medical-conditions: (optional (string-ascii 300)),
        insurance-info: (optional (string-ascii 100)),
        preferred-providers: (list 10 principal),
        total-bookings: uint,
        active: bool
    }
)

(define-map dispute-cases
    uint
    {
        complainant: principal,
        respondent: principal,
        dispute-type: (string-ascii 50),
        description: (string-ascii 500),
        evidence: (optional (buff 32)),
        filed-date: uint,
        resolution-deadline: uint,
        status: (string-ascii 20),
        mediator: (optional principal),
        resolution: (optional (string-ascii 300))
    }
)

(define-map provider-schedules
    { provider: principal, date: uint }
    (list 24 bool) ;; Hourly availability for the day
)

;; Private Functions
(define-private (is-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (generate-booking-id)
    (let (
        (id (var-get next-booking-id))
    )
        (var-set next-booking-id (+ id u1))
        id
    )
)

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (calculate-provider-payout (total-cost uint) (platform-fee uint))
    (- total-cost platform-fee)
)

(define-private (is-valid-status (status uint))
    (and (>= status status-pending) (<= status status-disputed))
)

(define-private (can-update-booking (booking-status uint))
    (or (is-eq booking-status status-pending) (is-eq booking-status status-confirmed))
)

(define-private (now)
    burn-block-height
)

(define-private (add-booking-update (booking-id uint) (update-type (string-ascii 30)) (message (string-ascii 200)))
    ;; Simplified - in full implementation would track sequence numbers
    (map-set booking-updates { booking-id: booking-id, update-sequence: u1 } {
        update-type: update-type,
        message: message,
        timestamp: (now),
        sender: tx-sender
    })
)

;; Public Functions

;; Register client profile
(define-public (register-client
    (name (string-ascii 100))
    (age uint)
    (latitude int)
    (longitude int)
    (care-needs (list 5 (string-ascii 50)))
    (medical-conditions (optional (string-ascii 300)))
    (insurance-info (optional (string-ascii 100)))
)
    (let (
        (client-record {
            name: name,
            age: age,
            location: { latitude: latitude, longitude: longitude },
            care-needs: care-needs,
            emergency-contacts: (list),
            medical-conditions: medical-conditions,
            insurance-info: insurance-info,
            preferred-providers: (list),
            total-bookings: u0,
            active: true
        })
    )
        (map-set client-profiles tx-sender client-record)
        (ok true)
    )
)

;; Create service booking
(define-public (create-booking
    (provider principal)
    (service-type (string-ascii 50))
    (scheduled-date uint)
    (duration-hours uint)
    (total-cost uint)
    (special-requirements (optional (string-ascii 300)))
    (emergency-booking bool)
)
    (let (
        (booking-id (generate-booking-id))
        (platform-fee (calculate-platform-fee total-cost))
        (provider-payout (calculate-provider-payout total-cost platform-fee))
        (confirmation-deadline (+ (now) (if emergency-booking u72 u432))) ;; 30 mins for emergency, 3 hours for regular
        (booking-record {
            client: tx-sender,
            provider: provider,
            service-type: service-type,
            scheduled-date: scheduled-date,
            duration-hours: duration-hours,
            total-cost: total-cost,
            platform-fee: platform-fee,
            provider-payout: provider-payout,
            status: status-pending,
            created-date: (now),
            confirmation-deadline: confirmation-deadline,
            special-requirements: special-requirements,
            emergency-booking: emergency-booking
        })
        (payment-record {
            amount-escrowed: total-cost,
            escrow-release-date: (+ scheduled-date (* duration-hours u144) (var-get escrow-release-delay)),
            payment-released: false,
            refund-amount: u0,
            payment-method: "STX"
        })
    )
        (asserts! (is-some (map-get? client-profiles tx-sender)) err-not-found)
        (asserts! (> scheduled-date (now)) err-past-deadline)
        ;; In real implementation, would check provider availability and transfer STX to escrow
        
        (map-set service-bookings booking-id booking-record)
        (map-set booking-payments booking-id payment-record)
        (var-set total-bookings (+ (var-get total-bookings) u1))
        
        (add-booking-update booking-id "booking-created" "New service booking created")
        (print { action: "booking-created", booking-id: booking-id, client: tx-sender, provider: provider })
        (ok booking-id)
    )
)

;; Confirm booking (provider only)
(define-public (confirm-booking (booking-id uint) (accept bool))
    (let (
        (booking (unwrap! (map-get? service-bookings booking-id) err-not-found))
        (new-status (if accept status-confirmed status-cancelled))
        (updated-booking (merge booking { status: new-status }))
    )
        (asserts! (is-eq (get provider booking) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status booking) status-pending) err-invalid-status)
        (asserts! (< (now) (get confirmation-deadline booking)) err-past-deadline)
        
        (map-set service-bookings booking-id updated-booking)
        (add-booking-update booking-id "booking-confirmed" (if accept "Booking confirmed by provider" "Booking declined by provider"))
        
        (print { action: "booking-confirmed", booking-id: booking-id, accepted: accept, provider: tx-sender })
        (ok accept)
    )
)

;; Update booking status
(define-public (update-booking-status (booking-id uint) (new-status uint))
    (let (
        (booking (unwrap! (map-get? service-bookings booking-id) err-not-found))
        (updated-booking (merge booking { status: new-status }))
    )
        (asserts! (is-valid-status new-status) err-invalid-status)
        (asserts! (or (is-eq tx-sender (get client booking)) (is-eq tx-sender (get provider booking))) err-unauthorized)
        
        (map-set service-bookings booking-id updated-booking)
        (add-booking-update booking-id "status-updated" "Booking status updated")
        
        (ok true)
    )
)

;; Add service agreement details
(define-public (add-service-agreement
    (booking-id uint)
    (care-plan (optional (string-ascii 500)))
    (medical-notes (optional (string-ascii 300)))
    (emergency-contacts (list 2 { name: (string-ascii 50), phone: (string-ascii 20) }))
    (accessibility-needs (optional (string-ascii 200)))
    (medication-schedule (optional (string-ascii 400)))
)
    (let (
        (booking (unwrap! (map-get? service-bookings booking-id) err-not-found))
        (agreement-record {
            care-plan: care-plan,
            medical-notes: medical-notes,
            emergency-contacts: emergency-contacts,
            accessibility-needs: accessibility-needs,
            medication-schedule: medication-schedule
        })
    )
        (asserts! (is-eq tx-sender (get client booking)) err-unauthorized)
        (asserts! (can-update-booking (get status booking)) err-invalid-status)
        
        (map-set service-agreements booking-id agreement-record)
        (add-booking-update booking-id "agreement-added" "Service agreement details added")
        
        (ok true)
    )
)

;; Complete service (provider marks as completed)
(define-public (complete-service (booking-id uint) (completion-notes (optional (string-ascii 200))))
    (let (
        (booking (unwrap! (map-get? service-bookings booking-id) err-not-found))
        (updated-booking (merge booking { status: status-completed }))
    )
        (asserts! (is-eq tx-sender (get provider booking)) err-unauthorized)
        (asserts! (is-eq (get status booking) status-in-progress) err-invalid-status)
        
        (map-set service-bookings booking-id updated-booking)
        (add-booking-update booking-id "service-completed" "Service marked as completed by provider")
        
        (print { action: "service-completed", booking-id: booking-id, provider: tx-sender })
        (ok true)
    )
)

;; Release payment from escrow
(define-public (release-payment (booking-id uint))
    (let (
        (booking (unwrap! (map-get? service-bookings booking-id) err-not-found))
        (payment (unwrap! (map-get? booking-payments booking-id) err-not-found))
        (updated-payment (merge payment { payment-released: true }))
    )
        (asserts! (is-eq (get status booking) status-completed) err-invalid-status)
        (asserts! (>= (now) (get escrow-release-date payment)) err-past-deadline)
        (asserts! (not (get payment-released payment)) err-invalid-status)
        
        ;; In real implementation, would transfer STX from escrow to provider
        (map-set booking-payments booking-id updated-payment)
        (add-booking-update booking-id "payment-released" "Payment released to provider")
        
        (print { action: "payment-released", booking-id: booking-id, amount: (get provider-payout booking) })
        (ok true)
    )
)

;; File dispute
(define-public (file-dispute
    (booking-id uint)
    (dispute-type (string-ascii 50))
    (description (string-ascii 500))
    (evidence (optional (buff 32)))
)
    (let (
        (booking (unwrap! (map-get? service-bookings booking-id) err-not-found))
        (dispute-record {
            complainant: tx-sender,
            respondent: (if (is-eq tx-sender (get client booking)) (get provider booking) (get client booking)),
            dispute-type: dispute-type,
            description: description,
            evidence: evidence,
            filed-date: (now),
            resolution-deadline: (+ (now) (var-get dispute-window)),
            status: "open",
            mediator: none,
            resolution: none
        })
        (updated-booking (merge booking { status: status-disputed }))
    )
        (asserts! (or (is-eq tx-sender (get client booking)) (is-eq tx-sender (get provider booking))) err-unauthorized)
        
        (map-set dispute-cases booking-id dispute-record)
        (map-set service-bookings booking-id updated-booking)
        (add-booking-update booking-id "dispute-filed" "Dispute filed for this booking")
        
        (print { action: "dispute-filed", booking-id: booking-id, complainant: tx-sender })
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-booking (booking-id uint))
    (map-get? service-bookings booking-id)
)

(define-read-only (get-booking-payment (booking-id uint))
    (map-get? booking-payments booking-id)
)

(define-read-only (get-service-agreement (booking-id uint))
    (map-get? service-agreements booking-id)
)

(define-read-only (get-client-profile (client principal))
    (map-get? client-profiles client)
)

(define-read-only (get-dispute-case (booking-id uint))
    (map-get? dispute-cases booking-id)
)

(define-read-only (get-booking-update (booking-id uint) (sequence uint))
    (map-get? booking-updates { booking-id: booking-id, update-sequence: sequence })
)

(define-read-only (get-marketplace-stats)
    {
        total-bookings: (var-get total-bookings),
        platform-fee-rate: (var-get platform-fee-rate),
        escrow-delay: (var-get escrow-release-delay),
        dispute-window: (var-get dispute-window)
    }
)

(define-read-only (calculate-booking-cost (base-cost uint))
    {
        total-cost: base-cost,
        platform-fee: (calculate-platform-fee base-cost),
        provider-payout: (calculate-provider-payout base-cost (calculate-platform-fee base-cost))
    }
)


;; title: service-marketplace
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

