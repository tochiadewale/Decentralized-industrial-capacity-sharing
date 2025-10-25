;; Capacity Utilization Optimizer
;; Lists available capacity, matches to demand, manages scheduling,
;; coordinates production, settles payments, and guarantees quality

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-unavailable (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-already-verified (err u106))
(define-constant err-insufficient-verifications (err u107))
(define-constant err-insufficient-funds (err u108))

;; Data Variables
(define-data-var capacity-nonce uint u0)
(define-data-var booking-nonce uint u0)
(define-data-var verifier-nonce uint u0)
(define-data-var min-verifications-required uint u2)

;; Status Constants
(define-constant status-available u1)
(define-constant status-booked u2)
(define-constant status-in-production u3)
(define-constant status-completed u4)
(define-constant status-verified u5)
(define-constant status-cancelled u6)

;; Data Maps

;; Facility Profiles
(define-map facilities
    { facility: principal }
    {
        name: (string-ascii 100),
        location: (string-ascii 100),
        certifications: (string-ascii 200),
        total-capacity-listed: uint,
        completed-bookings: uint,
        rating-sum: uint,
        rating-count: uint,
        registered-at: uint
    }
)

;; Capacity Listings
(define-map capacity-listings
    { capacity-id: uint }
    {
        facility: principal,
        equipment-type: (string-ascii 100),
        capacity-units: uint,
        available-units: uint,
        price-per-unit: uint,
        start-time: uint,
        end-time: uint,
        certifications: (string-ascii 200),
        status: uint,
        created-at: uint
    }
)

;; Bookings
(define-map bookings
    { booking-id: uint }
    {
        capacity-id: uint,
        buyer: principal,
        facility: principal,
        units-booked: uint,
        total-cost: uint,
        start-time: uint,
        end-time: uint,
        status: uint,
        created-at: uint
    }
)

;; Production Status
(define-map production-status
    { booking-id: uint }
    {
        started-at: uint,
        completed-at: uint,
        quality-notes: (string-ascii 200),
        verification-count: uint,
        is-verified: bool
    }
)

;; Quality Verifiers
(define-map quality-verifiers
    { verifier: principal }
    {
        name: (string-ascii 100),
        certifications: (string-ascii 200),
        verifications-completed: uint,
        is-active: bool,
        registered-at: uint
    }
)

;; Verification Records
(define-map verifications
    { booking-id: uint, verifier: principal }
    {
        passed: bool,
        notes: (string-ascii 200),
        verified-at: uint
    }
)

;; Payments (Escrow)
(define-map payment-escrow
    { booking-id: uint }
    {
        amount: uint,
        deposited-at: uint,
        released: bool,
        released-at: uint
    }
)

;; Ratings
(define-map facility-ratings
    { booking-id: uint }
    {
        buyer: principal,
        facility: principal,
        rating: uint,
        review: (string-ascii 200),
        created-at: uint
    }
)

;; Private Functions

(define-private (is-capacity-available (capacity-id uint) (units uint))
    (match (map-get? capacity-listings { capacity-id: capacity-id })
        capacity 
            (and
                (>= (get available-units capacity) units)
                (is-eq (get status capacity) status-available)
            )
        false
    )
)

;; Public Functions

;; Register Facility
(define-public (register-facility 
    (name (string-ascii 100))
    (location (string-ascii 100))
    (certifications (string-ascii 200)))
    (begin
        (asserts! (is-none (map-get? facilities { facility: tx-sender })) (err u102))
        (ok (map-set facilities
            { facility: tx-sender }
            {
                name: name,
                location: location,
                certifications: certifications,
                total-capacity-listed: u0,
                completed-bookings: u0,
                rating-sum: u0,
                rating-count: u0,
                registered-at: block-height
            }
        ))
    )
)

;; List Capacity
(define-public (list-capacity
    (equipment-type (string-ascii 100))
    (capacity-units uint)
    (price-per-unit uint)
    (start-time uint)
    (end-time uint)
    (certifications (string-ascii 200)))
    (let
        (
            (capacity-id (var-get capacity-nonce))
            (facility-data (unwrap! (map-get? facilities { facility: tx-sender }) err-unauthorized))
        )
        (asserts! (> capacity-units u0) err-invalid-amount)
        (asserts! (> price-per-unit u0) err-invalid-amount)
        
        (map-set capacity-listings
            { capacity-id: capacity-id }
            {
                facility: tx-sender,
                equipment-type: equipment-type,
                capacity-units: capacity-units,
                available-units: capacity-units,
                price-per-unit: price-per-unit,
                start-time: start-time,
                end-time: end-time,
                certifications: certifications,
                status: status-available,
                created-at: block-height
            }
        )
        
        (map-set facilities
            { facility: tx-sender }
            (merge facility-data { 
                total-capacity-listed: (+ (get total-capacity-listed facility-data) capacity-units)
            })
        )
        
        (var-set capacity-nonce (+ capacity-id u1))
        (ok capacity-id)
    )
)

;; Book Capacity
(define-public (book-capacity (capacity-id uint) (units uint))
    (let
        (
            (capacity (unwrap! (map-get? capacity-listings { capacity-id: capacity-id }) err-not-found))
            (booking-id (var-get booking-nonce))
            (total-cost (* units (get price-per-unit capacity)))
        )
        (asserts! (is-capacity-available capacity-id units) err-unavailable)
        
        ;; Transfer payment to escrow
        (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
        
        ;; Create booking
        (map-set bookings
            { booking-id: booking-id }
            {
                capacity-id: capacity-id,
                buyer: tx-sender,
                facility: (get facility capacity),
                units-booked: units,
                total-cost: total-cost,
                start-time: (get start-time capacity),
                end-time: (get end-time capacity),
                status: status-booked,
                created-at: block-height
            }
        )
        
        ;; Update capacity availability
        (map-set capacity-listings
            { capacity-id: capacity-id }
            (merge capacity { 
                available-units: (- (get available-units capacity) units),
                status: (if (is-eq (- (get available-units capacity) units) u0)
                    status-booked
                    status-available
                )
            })
        )
        
        ;; Record escrow
        (map-set payment-escrow
            { booking-id: booking-id }
            {
                amount: total-cost,
                deposited-at: block-height,
                released: false,
                released-at: u0
            }
        )
        
        ;; Initialize production status
        (map-set production-status
            { booking-id: booking-id }
            {
                started-at: u0,
                completed-at: u0,
                quality-notes: "",
                verification-count: u0,
                is-verified: false
            }
        )
        
        (var-set booking-nonce (+ booking-id u1))
        (ok booking-id)
    )
)

;; Start Production
(define-public (start-production (booking-id uint))
    (let
        (
            (booking (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found))
            (prod-status (unwrap! (map-get? production-status { booking-id: booking-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get facility booking)) err-unauthorized)
        (asserts! (is-eq (get status booking) status-booked) err-invalid-status)
        
        (map-set bookings
            { booking-id: booking-id }
            (merge booking { status: status-in-production })
        )
        
        (ok (map-set production-status
            { booking-id: booking-id }
            (merge prod-status { started-at: block-height })
        ))
    )
)

;; Complete Production
(define-public (complete-production (booking-id uint) (quality-notes (string-ascii 200)))
    (let
        (
            (booking (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found))
            (prod-status (unwrap! (map-get? production-status { booking-id: booking-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get facility booking)) err-unauthorized)
        (asserts! (is-eq (get status booking) status-in-production) err-invalid-status)
        
        (map-set bookings
            { booking-id: booking-id }
            (merge booking { status: status-completed })
        )
        
        (ok (map-set production-status
            { booking-id: booking-id }
            (merge prod-status { 
                completed-at: block-height,
                quality-notes: quality-notes
            })
        ))
    )
)

;; Register Quality Verifier
(define-public (register-verifier
    (name (string-ascii 100))
    (certifications (string-ascii 200)))
    (begin
        (asserts! (is-none (map-get? quality-verifiers { verifier: tx-sender })) (err u102))
        (ok (map-set quality-verifiers
            { verifier: tx-sender }
            {
                name: name,
                certifications: certifications,
                verifications-completed: u0,
                is-active: true,
                registered-at: block-height
            }
        ))
    )
)

;; Verify Quality
(define-public (verify-quality
    (booking-id uint)
    (passed bool)
    (notes (string-ascii 200)))
    (let
        (
            (verifier-data (unwrap! (map-get? quality-verifiers { verifier: tx-sender }) err-unauthorized))
            (booking (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found))
            (prod-status (unwrap! (map-get? production-status { booking-id: booking-id }) err-not-found))
            (existing-verification (map-get? verifications { booking-id: booking-id, verifier: tx-sender }))
        )
        (asserts! (get is-active verifier-data) err-unauthorized)
        (asserts! (is-eq (get status booking) status-completed) err-invalid-status)
        (asserts! (is-none existing-verification) err-already-verified)
        
        (map-set verifications
            { booking-id: booking-id, verifier: tx-sender }
            {
                passed: passed,
                notes: notes,
                verified-at: block-height
            }
        )
        
        (let
            (
                (new-count (+ (get verification-count prod-status) u1))
                (min-required (var-get min-verifications-required))
            )
            (map-set production-status
                { booking-id: booking-id }
                (merge prod-status {
                    verification-count: new-count,
                    is-verified: (and (>= new-count min-required) passed)
                })
            )
            
            (if (and (>= new-count min-required) passed)
                (map-set bookings
                    { booking-id: booking-id }
                    (merge booking { status: status-verified })
                )
                true
            )
        )
        
        (map-set quality-verifiers
            { verifier: tx-sender }
            (merge verifier-data { 
                verifications-completed: (+ (get verifications-completed verifier-data) u1)
            })
        )
        (ok true)
    )
)

;; Release Payment
(define-public (release-payment (booking-id uint))
    (let
        (
            (booking (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found))
            (escrow (unwrap! (map-get? payment-escrow { booking-id: booking-id }) err-not-found))
            (prod-status (unwrap! (map-get? production-status { booking-id: booking-id }) err-not-found))
            (facility-data (unwrap! (map-get? facilities { facility: (get facility booking) }) err-not-found))
        )
        (asserts! (is-eq (get status booking) status-verified) err-invalid-status)
        (asserts! (not (get released escrow)) (err u102))
        (asserts! (get is-verified prod-status) err-insufficient-verifications)
        
        ;; Release payment from escrow to facility
        (try! (as-contract (stx-transfer? (get amount escrow) tx-sender (get facility booking))))
        
        (map-set payment-escrow
            { booking-id: booking-id }
            (merge escrow { 
                released: true,
                released-at: block-height
            })
        )
        
        (map-set facilities
            { facility: (get facility booking) }
            (merge facility-data { 
                completed-bookings: (+ (get completed-bookings facility-data) u1)
            })
        )
        (ok true)
    )
)

;; Rate Facility
(define-public (rate-facility
    (booking-id uint)
    (rating uint)
    (review (string-ascii 200)))
    (let
        (
            (booking (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found))
            (facility-data (unwrap! (map-get? facilities { facility: (get facility booking) }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get buyer booking)) err-unauthorized)
        (asserts! (is-eq (get status booking) status-verified) err-invalid-status)
        (asserts! (<= rating u5) err-invalid-amount)
        
        (map-set facility-ratings
            { booking-id: booking-id }
            {
                buyer: tx-sender,
                facility: (get facility booking),
                rating: rating,
                review: review,
                created-at: block-height
            }
        )
        
        (ok (map-set facilities
            { facility: (get facility booking) }
            (merge facility-data {
                rating-sum: (+ (get rating-sum facility-data) rating),
                rating-count: (+ (get rating-count facility-data) u1)
            })
        ))
    )
)

;; Read-only Functions

(define-read-only (get-facility (facility principal))
    (map-get? facilities { facility: facility })
)

(define-read-only (get-capacity (capacity-id uint))
    (map-get? capacity-listings { capacity-id: capacity-id })
)

(define-read-only (get-booking (booking-id uint))
    (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-production-status (booking-id uint))
    (map-get? production-status { booking-id: booking-id })
)

(define-read-only (get-verifier (verifier principal))
    (map-get? quality-verifiers { verifier: verifier })
)

(define-read-only (get-verification (booking-id uint) (verifier principal))
    (map-get? verifications { booking-id: booking-id, verifier: verifier })
)

(define-read-only (get-escrow (booking-id uint))
    (map-get? payment-escrow { booking-id: booking-id })
)

(define-read-only (get-rating (booking-id uint))
    (map-get? facility-ratings { booking-id: booking-id })
)

(define-read-only (calculate-average-rating (facility principal))
    (match (map-get? facilities { facility: facility })
        facility-data
            (if (> (get rating-count facility-data) u0)
                (ok (/ (get rating-sum facility-data) (get rating-count facility-data)))
                (ok u0)
            )
        err-not-found
    )
)

