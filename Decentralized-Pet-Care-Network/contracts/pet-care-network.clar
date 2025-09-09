;; Decentralized Pet Care Network Smart Contract
;; A community-driven platform for pet sitting and care services

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_SERVICE_NOT_FOUND (err u404))
(define-constant ERR_ALREADY_BOOKED (err u409))
(define-constant ERR_INSUFFICIENT_FUNDS (err u402))
(define-constant ERR_INVALID_STATUS (err u403))
(define-constant ERR_REVIEW_EXISTS (err u410))
(define-constant ERR_SELF_BOOKING (err u411))

;; Data Variables
(define-data-var service-id-nonce uint u0)
(define-data-var booking-id-nonce uint u0)
(define-data-var platform-fee uint u250) ;; 2.5% fee
(define-data-var contract-balance uint u0)

;; Data Maps
(define-map caregivers principal {
    name: (string-ascii 50),
    description: (string-ascii 500),
    hourly-rate: uint,
    total-earnings: uint,
    rating: uint,
    total-reviews: uint,
    is-active: bool,
    services-offered: (list 10 (string-ascii 50)),
    availability-start: uint,
    availability-end: uint
})

(define-map pet-owners principal {
    name: (string-ascii 50),
    total-bookings: uint,
    total-spent: uint
})

(define-map services uint {
    caregiver: principal,
    service-type: (string-ascii 50),
    description: (string-ascii 300),
    hourly-rate: uint,
    location: (string-ascii 100),
    pet-types: (list 5 (string-ascii 20)),
    is-available: bool,
    created-at: uint
})

(define-map bookings uint {
    service-id: uint,
    pet-owner: principal,
    caregiver: principal,
    start-time: uint,
    end-time: uint,
    total-cost: uint,
    status: (string-ascii 20), ;; pending, confirmed, completed, cancelled
    pet-details: (string-ascii 200),
    special-instructions: (string-ascii 300),
    created-at: uint
})

(define-map reviews {service-id: uint, reviewer: principal} {
    rating: uint,
    comment: (string-ascii 300),
    created-at: uint
})

(define-map escrow uint {
    amount: uint,
    released: bool,
    booking-id: uint
})

;; Private Functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER))

(define-private (calculate-fee (amount uint))
    (/ (* amount (var-get platform-fee)) u10000))

(define-private (update-caregiver-rating (caregiver principal) (new-rating uint))
    (let ((caregiver-data (unwrap! (map-get? caregivers caregiver) false)))
        (let ((current-rating (get rating caregiver-data))
              (current-reviews (get total-reviews caregiver-data))
              (new-total-reviews (+ current-reviews u1))
              (new-avg-rating (/ (+ (* current-rating current-reviews) new-rating) new-total-reviews)))
            (map-set caregivers caregiver 
                (merge caregiver-data {
                    rating: new-avg-rating,
                    total-reviews: new-total-reviews
                })))))

;; Public Functions

;; Register as a pet caregiver
(define-public (register-caregiver (name (string-ascii 50)) 
                                  (description (string-ascii 500))
                                  (hourly-rate uint)
                                  (services-offered (list 10 (string-ascii 50)))
                                  (availability-start uint)
                                  (availability-end uint))
    (begin
        (asserts! (> hourly-rate u0) ERR_INVALID_AMOUNT)
        (map-set caregivers tx-sender {
            name: name,
            description: description,
            hourly-rate: hourly-rate,
            total-earnings: u0,
            rating: u0,
            total-reviews: u0,
            is-active: true,
            services-offered: services-offered,
            availability-start: availability-start,
            availability-end: availability-end
        })
        (ok true)))

;; Register as a pet owner
(define-public (register-pet-owner (name (string-ascii 50)))
    (begin
        (map-set pet-owners tx-sender {
            name: name,
            total-bookings: u0,
            total-spent: u0
        })
        (ok true)))

;; Create a service offering
(define-public (create-service (service-type (string-ascii 50))
                              (description (string-ascii 300))
                              (hourly-rate uint)
                              (location (string-ascii 100))
                              (pet-types (list 5 (string-ascii 20))))
    (let ((service-id (var-get service-id-nonce)))
        (asserts! (is-some (map-get? caregivers tx-sender)) ERR_NOT_AUTHORIZED)
        (asserts! (> hourly-rate u0) ERR_INVALID_AMOUNT)
        (map-set services service-id {
            caregiver: tx-sender,
            service-type: service-type,
            description: description,
            hourly-rate: hourly-rate,
            location: location,
            pet-types: pet-types,
            is-available: true,
            created-at: block-height
        })
        (var-set service-id-nonce (+ service-id u1))
        (ok service-id)))

;; Book a service
(define-public (book-service (service-id uint)
                            (start-time uint)
                            (end-time uint)
                            (pet-details (string-ascii 200))
                            (special-instructions (string-ascii 300)))
    (let ((service (unwrap! (map-get? services service-id) ERR_SERVICE_NOT_FOUND))
          (booking-id (var-get booking-id-nonce))
          (caregiver (get caregiver service))
          (hours (/ (- end-time start-time) u3600))
          (total-cost (* hours (get hourly-rate service)))
          (fee (calculate-fee total-cost))
          (total-with-fee (+ total-cost fee)))
        
        (asserts! (not (is-eq tx-sender caregiver)) ERR_SELF_BOOKING)
        (asserts! (is-some (map-get? pet-owners tx-sender)) ERR_NOT_AUTHORIZED)
        (asserts! (get is-available service) ERR_ALREADY_BOOKED)
        (asserts! (> end-time start-time) ERR_INVALID_AMOUNT)
        (asserts! (>= (stx-get-balance tx-sender) total-with-fee) ERR_INSUFFICIENT_FUNDS)
        
        ;; Transfer funds to escrow
        (try! (stx-transfer? total-with-fee tx-sender (as-contract tx-sender)))
        
        ;; Create booking
        (map-set bookings booking-id {
            service-id: service-id,
            pet-owner: tx-sender,
            caregiver: caregiver,
            start-time: start-time,
            end-time: end-time,
            total-cost: total-cost,
            status: "pending",
            pet-details: pet-details,
            special-instructions: special-instructions,
            created-at: block-height
        })
        
        ;; Create escrow entry
        (map-set escrow booking-id {
            amount: total-with-fee,
            released: false,
            booking-id: booking-id
        })
        
        ;; Update booking nonce
        (var-set booking-id-nonce (+ booking-id u1))
        
        ;; Update pet owner stats
        (let ((owner-data (unwrap! (map-get? pet-owners tx-sender) ERR_NOT_AUTHORIZED)))
            (map-set pet-owners tx-sender 
                (merge owner-data {
                    total-bookings: (+ (get total-bookings owner-data) u1),
                    total-spent: (+ (get total-spent owner-data) total-cost)
                })))
        
        (ok booking-id)))

;; Confirm booking (caregiver)
(define-public (confirm-booking (booking-id uint))
    (let ((booking (unwrap! (map-get? bookings booking-id) ERR_SERVICE_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get caregiver booking)) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status booking) "pending") ERR_INVALID_STATUS)
        
        (map-set bookings booking-id (merge booking {status: "confirmed"}))
        (ok true)))

;; Complete service (caregiver)
(define-public (complete-service (booking-id uint))
    (let ((booking (unwrap! (map-get? bookings booking-id) ERR_SERVICE_NOT_FOUND))
          (escrow-data (unwrap! (map-get? escrow booking-id) ERR_SERVICE_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender (get caregiver booking)) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status booking) "confirmed") ERR_INVALID_STATUS)
        (asserts! (not (get released escrow-data)) ERR_INVALID_STATUS)
        
        ;; Update booking status
        (map-set bookings booking-id (merge booking {status: "completed"}))
        
        ;; Release payment
        (let ((caregiver (get caregiver booking))
              (total-cost (get total-cost booking))
              (fee (calculate-fee total-cost)))
            
            ;; Transfer payment to caregiver
            (try! (as-contract (stx-transfer? total-cost tx-sender caregiver)))
            
            ;; Update platform balance
            (var-set contract-balance (+ (var-get contract-balance) fee))
            
            ;; Update escrow
            (map-set escrow booking-id (merge escrow-data {released: true}))
            
            ;; Update caregiver earnings
            (let ((caregiver-data (unwrap! (map-get? caregivers caregiver) ERR_NOT_AUTHORIZED)))
                (map-set caregivers caregiver 
                    (merge caregiver-data {
                        total-earnings: (+ (get total-earnings caregiver-data) total-cost)
                    }))))
        
        (ok true)))

;; Cancel booking (pet owner or caregiver)
(define-public (cancel-booking (booking-id uint))
    (let ((booking (unwrap! (map-get? bookings booking-id) ERR_SERVICE_NOT_FOUND))
          (escrow-data (unwrap! (map-get? escrow booking-id) ERR_SERVICE_NOT_FOUND)))
        
        (asserts! (or (is-eq tx-sender (get pet-owner booking))
                     (is-eq tx-sender (get caregiver booking))) ERR_NOT_AUTHORIZED)
        (asserts! (or (is-eq (get status booking) "pending")
                     (is-eq (get status booking) "confirmed")) ERR_INVALID_STATUS)
        (asserts! (not (get released escrow-data)) ERR_INVALID_STATUS)
        
        ;; Refund to pet owner
        (try! (as-contract (stx-transfer? (get amount escrow-data) tx-sender (get pet-owner booking))))
        
        ;; Update booking status
        (map-set bookings booking-id (merge booking {status: "cancelled"}))
        
        ;; Update escrow
        (map-set escrow booking-id (merge escrow-data {released: true}))
        
        (ok true)))

;; Leave a review
(define-public (leave-review (service-id uint) (rating uint) (comment (string-ascii 300)))
    (let ((service (unwrap! (map-get? services service-id) ERR_SERVICE_NOT_FOUND)))
        (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_AMOUNT)
        (asserts! (is-none (map-get? reviews {service-id: service-id, reviewer: tx-sender})) ERR_REVIEW_EXISTS)
        
        (map-set reviews {service-id: service-id, reviewer: tx-sender} {
            rating: rating,
            comment: comment,
            created-at: block-height
        })
        
        ;; Update caregiver rating
        (update-caregiver-rating (get caregiver service) rating)
        
        (ok true)))

;; Read-only functions
(define-read-only (get-caregiver (caregiver principal))
    (map-get? caregivers caregiver))

(define-read-only (get-pet-owner (owner principal))
    (map-get? pet-owners owner))

(define-read-only (get-service (service-id uint))
    (map-get? services service-id))

(define-read-only (get-booking (booking-id uint))
    (map-get? bookings booking-id))

(define-read-only (get-review (service-id uint) (reviewer principal))
    (map-get? reviews {service-id: service-id, reviewer: reviewer}))

(define-read-only (get-platform-stats)
    {
        total-services: (var-get service-id-nonce),
        total-bookings: (var-get booking-id-nonce),
        platform-fee: (var-get platform-fee),
        contract-balance: (var-get contract-balance)
    })

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
        (asserts! (<= new-fee u1000) ERR_INVALID_AMOUNT) ;; Max 10% fee
        (var-set platform-fee new-fee)
        (ok true)))

(define-public (withdraw-fees (amount uint))
    (begin
        (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
        (asserts! (<= amount (var-get contract-balance)) ERR_INSUFFICIENT_FUNDS)
        (try! (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER)))
        (var-set contract-balance (- (var-get contract-balance) amount))
        (ok true)))