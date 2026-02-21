;; title: yacht_charter_booking_platform
;; version: 1.0.0
;; summary: Smart contract for Yacht Charter Booking Platform

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-DATES u400)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INSUFFICIENT-PAYMENT u402)

(define-data-var total-bookings uint u0)
(define-data-var platform-balance uint u0)

(define-map yachts
  { yacht-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    daily-rate: uint,
    capacity: uint,
    available: bool
  }
)

(define-map bookings
  { booking-id: uint }
  {
    yacht-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    paid: bool
  }
)

(define-map yacht-availability
  { yacht-id: uint, block-height: uint }
  { is-available: bool }
)

(define-map renter-history
  { renter: principal }
  { total-bookings: uint, total-spent: uint }
)

(define-public (register-yacht (yacht-id uint) (name (string-ascii 100)) (daily-rate uint) (capacity uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set yachts
      { yacht-id: yacht-id }
      {
        owner: tx-sender,
        name: name,
        daily-rate: daily-rate,
        capacity: capacity,
        available: true
      }
    )
    (ok yacht-id)
  )
)

(define-public (book-yacht (yacht-id uint) (start-block uint) (end-block uint))
  (let
    (
      (yacht (map-get? yachts { yacht-id: yacht-id }))
      (booking-id (+ (var-get total-bookings) u1))
      (duration (- end-block start-block))
      (daily-rate (default-to u0 (get daily-rate yacht)))
      (total-cost (* duration daily-rate))
    )
    (asserts! (is-some yacht) (err ERR-NOT-FOUND))
    (asserts! (> duration u0) (err ERR-INVALID-DATES))
    (asserts! (get available (unwrap-panic yacht)) (err ERR-ALREADY-BOOKED))
    (map-set bookings
      { booking-id: booking-id }
      {
        yacht-id: yacht-id,
        renter: tx-sender,
        start-block: start-block,
        end-block: end-block,
        total-cost: total-cost,
        paid: false
      }
    )
    (var-set total-bookings booking-id)
    (ok booking-id)
  )
)

(define-public (pay-booking (booking-id uint) (amount uint))
  (let
    (
      (booking (map-get? bookings { booking-id: booking-id }))
      (cost (default-to u0 (get total-cost booking)))
    )
    (asserts! (is-some booking) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (get renter (unwrap-panic booking))) (err ERR-UNAUTHORIZED))
    (asserts! (>= amount cost) (err ERR-INSUFFICIENT-PAYMENT))
    (map-set bookings
      { booking-id: booking-id }
      (merge (unwrap-panic booking) { paid: true })
    )
    (var-set platform-balance (+ (var-get platform-balance) cost))
    (ok booking-id)
  )
)

(define-public (cancel-booking (booking-id uint))
  (let
    (
      (booking (map-get? bookings { booking-id: booking-id }))
    )
    (asserts! (is-some booking) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (get renter (unwrap-panic booking))) (err ERR-UNAUTHORIZED))
    (map-delete bookings { booking-id: booking-id })
    (ok true)
  )
)

(define-public (mark-yacht-unavailable (yacht-id uint))
  (let
    (
      (yacht (map-get? yachts { yacht-id: yacht-id }))
    )
    (asserts! (is-some yacht) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (get owner (unwrap-panic yacht))) (err ERR-UNAUTHORIZED))
    (map-set yachts
      { yacht-id: yacht-id }
      (merge (unwrap-panic yacht) { available: false })
    )
    (ok true)
  )
)

(define-read-only (get-yacht-info (yacht-id uint))
  (map-get? yachts { yacht-id: yacht-id })
)

(define-read-only (get-booking-details (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-platform-balance)
  (var-get platform-balance)
)
