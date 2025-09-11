;; Care Provider Registry Contract
;; Manages registration, verification, and reputation of eldercare service providers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-rating (err u104))
(define-constant err-service-unavailable (err u105))

;; Data Variables
(define-data-var next-provider-id uint u1)
(define-data-var total-providers uint u0)
(define-data-var verification-fee uint u5000000) ;; 5 STX in microSTX
(define-data-var min-rating uint u300) ;; 3.0 rating threshold

;; Data Maps
(define-map care-providers
    principal
    {
        provider-id: uint,
        name: (string-ascii 100),
        specializations: (list 10 (string-ascii 50)),
        qualifications: (list 5 (string-ascii 100)),
        location: { latitude: int, longitude: int, service-radius: uint },
        hourly-rate: uint,
        availability: (list 7 bool), ;; Days of week availability
        verified: bool,
        verification-date: (optional uint),
        total-ratings: uint,
        rating-sum: uint,
        total-services: uint,
        joined-date: uint,
        active: bool,
        emergency-certified: bool
    }
)

(define-map provider-services
    { provider: principal, service-type: (string-ascii 50) }
    {
        description: (string-ascii 300),
        base-price: uint,
        duration-hours: uint,
        requirements: (optional (string-ascii 200)),
        available: bool
    }
)

(define-map provider-reviews
    { provider: principal, reviewer: principal, service-id: uint }
    {
        rating: uint, ;; 1-5 stars * 100 (e.g., 450 = 4.5 stars)
        review-text: (optional (string-ascii 500)),
        service-type: (string-ascii 50),
        review-date: uint,
        verified-service: bool
    }
)

(define-map provider-certifications
    { provider: principal, cert-type: (string-ascii 50) }
    {
        issuer: (string-ascii 100),
        issue-date: uint,
        expiry-date: uint,
        cert-number: (string-ascii 50),
        verified: bool
    }
)

(define-map background-checks
    principal
    {
        check-type: (string-ascii 50),
        status: (string-ascii 20),
        completed-date: uint,
        valid-until: uint,
        agency: (string-ascii 100)
    }
)

(define-map service-history
    { provider: principal, client: principal, service-date: uint }
    {
        service-type: (string-ascii 50),
        duration: uint,
        cost: uint,
        status: (string-ascii 20),
        notes: (optional (string-ascii 300))
    }
)

(define-map emergency-contacts
    principal
    (list 3 { name: (string-ascii 50), phone: (string-ascii 20), relationship: (string-ascii 30) })
)

;; Private Functions
(define-private (is-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (generate-provider-id)
    (let (
        (id (var-get next-provider-id))
    )
        (var-set next-provider-id (+ id u1))
        id
    )
)

(define-private (calculate-rating (total-ratings uint) (rating-sum uint))
    (if (> total-ratings u0)
        (/ rating-sum total-ratings)
        u0
    )
)

(define-private (is-valid-rating (rating uint))
    (and (>= rating u100) (<= rating u500)) ;; 1.0 to 5.0 stars
)

(define-private (append-3 (lst (list 3 { name: (string-ascii 50), phone: (string-ascii 20), relationship: (string-ascii 30) })) (item { name: (string-ascii 50), phone: (string-ascii 20), relationship: (string-ascii 30) }))
    (unwrap-panic (as-max-len? (append lst item) u3))
)

;; Public Functions

;; Register as care provider
(define-public (register-provider
    (name (string-ascii 100))
    (specializations (list 10 (string-ascii 50)))
    (qualifications (list 5 (string-ascii 100)))
    (latitude int)
    (longitude int)
    (service-radius uint)
    (hourly-rate uint)
    (availability (list 7 bool))
)
    (let (
        (provider-id (generate-provider-id))
        (provider-record {
            provider-id: provider-id,
            name: name,
            specializations: specializations,
            qualifications: qualifications,
            location: { latitude: latitude, longitude: longitude, service-radius: service-radius },
            hourly-rate: hourly-rate,
            availability: availability,
            verified: false,
            verification-date: none,
            total-ratings: u0,
            rating-sum: u0,
            total-services: u0,
            joined-date: burn-block-height,
            active: true,
            emergency-certified: false
        })
    )
        (asserts! (is-none (map-get? care-providers tx-sender)) err-already-exists)
        
        (map-set care-providers tx-sender provider-record)
        (var-set total-providers (+ (var-get total-providers) u1))
        
        (print { action: "provider-registered", provider: tx-sender, id: provider-id })
        (ok provider-id)
    )
)

;; Add service offering
(define-public (add-service
    (service-type (string-ascii 50))
    (description (string-ascii 300))
    (base-price uint)
    (duration-hours uint)
    (requirements (optional (string-ascii 200)))
)
    (let (
        (service-record {
            description: description,
            base-price: base-price,
            duration-hours: duration-hours,
            requirements: requirements,
            available: true
        })
    )
        (asserts! (is-some (map-get? care-providers tx-sender)) err-not-found)
        
        (map-set provider-services { provider: tx-sender, service-type: service-type } service-record)
        (ok true)
    )
)

;; Update provider profile
(define-public (update-profile
    (hourly-rate uint)
    (availability (list 7 bool))
    (active bool)
)
    (let (
        (provider (unwrap! (map-get? care-providers tx-sender) err-not-found))
        (updated-provider (merge provider {
            hourly-rate: hourly-rate,
            availability: availability,
            active: active
        }))
    )
        (map-set care-providers tx-sender updated-provider)
        (ok true)
    )
)

;; Submit review for provider
(define-public (submit-review
    (provider principal)
    (service-id uint)
    (rating uint)
    (review-text (optional (string-ascii 500)))
    (service-type (string-ascii 50))
)
    (let (
        (provider-info (unwrap! (map-get? care-providers provider) err-not-found))
        (review-record {
            rating: rating,
            review-text: review-text,
            service-type: service-type,
            review-date: burn-block-height,
            verified-service: true ;; Simplified - in real system would verify actual service
        })
        (new-total (+ (get total-ratings provider-info) u1))
        (new-sum (+ (get rating-sum provider-info) rating))
        (updated-provider (merge provider-info {
            total-ratings: new-total,
            rating-sum: new-sum
        }))
    )
        (asserts! (is-valid-rating rating) err-invalid-rating)
        (asserts! (not (is-eq provider tx-sender)) err-unauthorized)
        
        (map-set provider-reviews { provider: provider, reviewer: tx-sender, service-id: service-id } review-record)
        (map-set care-providers provider updated-provider)
        
        (print { action: "review-submitted", provider: provider, rating: rating, reviewer: tx-sender })
        (ok true)
    )
)

;; Add certification
(define-public (add-certification
    (cert-type (string-ascii 50))
    (issuer (string-ascii 100))
    (issue-date uint)
    (expiry-date uint)
    (cert-number (string-ascii 50))
)
    (let (
        (cert-record {
            issuer: issuer,
            issue-date: issue-date,
            expiry-date: expiry-date,
            cert-number: cert-number,
            verified: false ;; Requires manual verification
        })
    )
        (asserts! (is-some (map-get? care-providers tx-sender)) err-not-found)
        
        (map-set provider-certifications { provider: tx-sender, cert-type: cert-type } cert-record)
        (ok true)
    )
)

;; Verify provider (admin only)
(define-public (verify-provider (provider principal) (emergency-certified bool))
    (let (
        (provider-info (unwrap! (map-get? care-providers provider) err-not-found))
        (updated-provider (merge provider-info {
            verified: true,
            verification-date: (some burn-block-height),
            emergency-certified: emergency-certified
        }))
    )
        (asserts! (is-owner) err-owner-only)
        
        (map-set care-providers provider updated-provider)
        (print { action: "provider-verified", provider: provider, emergency-certified: emergency-certified })
        (ok true)
    )
)

;; Add background check
(define-public (add-background-check
    (provider principal)
    (check-type (string-ascii 50))
    (status (string-ascii 20))
    (valid-until uint)
    (agency (string-ascii 100))
)
    (let (
        (check-record {
            check-type: check-type,
            status: status,
            completed-date: burn-block-height,
            valid-until: valid-until,
            agency: agency
        })
    )
        (asserts! (is-owner) err-owner-only)
        
        (map-set background-checks provider check-record)
        (ok true)
    )
)

;; Add emergency contacts
(define-public (add-emergency-contact (contact { name: (string-ascii 50), phone: (string-ascii 20), relationship: (string-ascii 30) }))
    (let (
        (current-contacts (default-to (list) (map-get? emergency-contacts tx-sender)))
        (updated-contacts (append-3 current-contacts contact))
    )
        (asserts! (is-some (map-get? care-providers tx-sender)) err-not-found)
        
        (map-set emergency-contacts tx-sender updated-contacts)
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-provider-info (provider principal))
    (map-get? care-providers provider)
)

(define-read-only (get-provider-service (provider principal) (service-type (string-ascii 50)))
    (map-get? provider-services { provider: provider, service-type: service-type })
)

(define-read-only (get-provider-rating (provider principal))
    (match (map-get? care-providers provider)
        provider-info (calculate-rating (get total-ratings provider-info) (get rating-sum provider-info))
        u0
    )
)

(define-read-only (get-review (provider principal) (reviewer principal) (service-id uint))
    (map-get? provider-reviews { provider: provider, reviewer: reviewer, service-id: service-id })
)

(define-read-only (get-certification (provider principal) (cert-type (string-ascii 50)))
    (map-get? provider-certifications { provider: provider, cert-type: cert-type })
)

(define-read-only (get-background-check (provider principal))
    (map-get? background-checks provider)
)

(define-read-only (get-emergency-contacts (provider principal))
    (default-to (list) (map-get? emergency-contacts provider))
)

(define-read-only (get-registry-stats)
    {
        total-providers: (var-get total-providers),
        verification-fee: (var-get verification-fee),
        min-rating: (var-get min-rating)
    }
)

(define-read-only (is-provider-available (provider principal))
    (match (map-get? care-providers provider)
        provider-info (and (get active provider-info) (get verified provider-info))
        false
    )
)


;; title: care-provider-registry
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

