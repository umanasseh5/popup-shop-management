;; Pop-up Shop Management Smart Contract
;; Manages temporary retail space bookings, permits, and sales tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-dates (err u103))
(define-constant err-location-occupied (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-permit-expired (err u106))

;; Data Variables
(define-data-var next-location-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var next-permit-id uint u1)

;; Data Maps

;; Location registry
(define-map locations 
  { location-id: uint } 
  {
    address: (string-ascii 256),
    size-sqft: uint,
    daily-rate: uint,
    amenities: (list 10 (string-ascii 50)),
    owner: principal,
    active: bool
  }
)

;; Booking registry
(define-map bookings 
  { booking-id: uint } 
  {
    location-id: uint,
    renter: principal,
    start-date: uint,
    end-date: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

;; Permit registry
(define-map permits 
  { permit-id: uint } 
  {
    booking-id: uint,
    permit-type: (string-ascii 50),
    issuer: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    status: (string-ascii 20),
    cost: uint
  }
)

;; Sales tracking
(define-map sales-records 
  { booking-id: uint, day: uint } 
  {
    revenue: uint,
    transactions: uint,
    recorded-at: uint
  }
)

;; Location occupancy tracking
(define-map location-schedule
  { location-id: uint, date: uint }
  { booking-id: uint }
)

;; Public Functions

;; Register a new location
(define-public (register-location 
    (address (string-ascii 256))
    (size-sqft uint)
    (daily-rate uint)
    (amenities (list 10 (string-ascii 50)))
  )
  (let 
    (
      (location-id (var-get next-location-id))
    )
    (map-set locations 
      { location-id: location-id }
      {
        address: address,
        size-sqft: size-sqft,
        daily-rate: daily-rate,
        amenities: amenities,
        owner: tx-sender,
        active: true
      }
    )
    (var-set next-location-id (+ location-id u1))
    (ok location-id)
  )
)

;; Create a booking
(define-public (create-booking 
    (location-id uint)
    (start-date uint)
    (end-date uint)
  )
  (let 
    (
      (booking-id (var-get next-booking-id))
      (location (unwrap! (map-get? locations { location-id: location-id }) err-not-found))
      (days (- end-date start-date))
      (total-cost (* days (get daily-rate location)))
    )
    ;; Validate dates
    (asserts! (< start-date end-date) err-invalid-dates)
    ;; Check if location exists and is active
    (asserts! (get active location) err-not-found)
    
    ;; Create booking
    (map-set bookings 
      { booking-id: booking-id }
      {
        location-id: location-id,
        renter: tx-sender,
        start-date: start-date,
        end-date: end-date,
        total-cost: total-cost,
        status: "confirmed",
        created-at: stacks-block-height
      }
    )
    
    ;; Mark booking date as occupied (simplified)
    (map-set location-schedule 
      { location-id: location-id, date: start-date }
      { booking-id: booking-id }
    )
    
    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)
  )
)

;; Issue a permit
(define-public (issue-permit 
    (booking-id uint)
    (permit-type (string-ascii 50))
    (issuer (string-ascii 100))
    (expiry-date uint)
    (cost uint)
  )
  (let 
    (
      (permit-id (var-get next-permit-id))
      (booking (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found))
    )
    ;; Only contract owner can issue permits
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set permits 
      { permit-id: permit-id }
      {
        booking-id: booking-id,
        permit-type: permit-type,
        issuer: issuer,
        issue-date: stacks-block-height,
        expiry-date: expiry-date,
        status: "active",
        cost: cost
      }
    )
    
    (var-set next-permit-id (+ permit-id u1))
    (ok permit-id)
  )
)

;; Record daily sales
(define-public (record-sales 
    (booking-id uint)
    (day uint)
    (revenue uint)
    (transactions uint)
  )
  (let 
    (
      (booking (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found))
    )
    ;; Only the renter can record sales
    (asserts! (is-eq tx-sender (get renter booking)) err-unauthorized)
    ;; Ensure day is within booking period
    (asserts! (and (>= day (get start-date booking)) (<= day (get end-date booking))) err-invalid-dates)
    
    (map-set sales-records 
      { booking-id: booking-id, day: day }
      {
        revenue: revenue,
        transactions: transactions,
        recorded-at: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; Update location status
(define-public (update-location-status (location-id uint) (active bool))
  (let 
    (
      (location (unwrap! (map-get? locations { location-id: location-id }) err-not-found))
    )
    ;; Only location owner can update
    (asserts! (is-eq tx-sender (get owner location)) err-unauthorized)
    
    (map-set locations 
      { location-id: location-id }
      (merge location { active: active })
    )
    
    (ok true)
  )
)

;; Read-only Functions

;; Get location details
(define-read-only (get-location (location-id uint))
  (map-get? locations { location-id: location-id })
)

;; Get booking details
(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

;; Get permit details
(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

;; Get sales record
(define-read-only (get-sales-record (booking-id uint) (day uint))
  (map-get? sales-records { booking-id: booking-id, day: day })
)

;; Check if location is available for a specific date
(define-read-only (is-location-available (location-id uint) (date uint))
  (is-none (map-get? location-schedule { location-id: location-id, date: date }))
)

;; Get revenue for a specific booking day
(define-read-only (get-booking-daily-revenue (booking-id uint) (day uint))
  (match (map-get? sales-records { booking-id: booking-id, day: day })
    sales-record (some (get revenue sales-record))
    none
  )
)

;; Private Functions

;; Get booking count for location owner
(define-read-only (get-location-booking-count (location-id uint))
  (let 
    (
      (location (map-get? locations { location-id: location-id }))
    )
    (match location
      loc-data (some u1)  ;; Simplified - would need separate counter in production
      none
    )
  )
)


;; title: popup-shop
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

