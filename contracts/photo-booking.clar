(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-booked (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))

(define-map photographers
  { photographer-id: principal }
  {
    name: (string-ascii 100),
    hourly-rate: uint,
    availability-status: (string-ascii 20),
    total-bookings: uint,
    rating: uint
  }
)

(define-map booking-sessions
  { booking-id: uint }
  {
    property-address: (string-ascii 200),
    client: principal,
    photographer: principal,
    session-date: uint,
    duration-hours: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map photo-deliverables
  { booking-id: uint }
  {
    total-photos: uint,
    virtual-tour-included: bool,
    delivery-date: (optional uint),
    client-approved: bool,
    metadata-hash: (optional (string-ascii 64))
  }
)

(define-data-var booking-counter uint u0)

(define-read-only (get-photographer (photographer-id principal))
  (map-get? photographers { photographer-id: photographer-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? booking-sessions { booking-id: booking-id })
)

(define-read-only (get-deliverables (booking-id uint))
  (map-get? photo-deliverables { booking-id: booking-id })
)

(define-public (register-photographer (name (string-ascii 100)) (hourly-rate uint))
  (begin
    (map-set photographers
      { photographer-id: tx-sender }
      {
        name: name,
        hourly-rate: hourly-rate,
        availability-status: "available",
        total-bookings: u0,
        rating: u5
      }
    )
    (ok true)
  )
)

(define-public (book-session (property-address (string-ascii 200)) (photographer principal) (session-date uint) (duration-hours uint))
  (let
    (
      (booking-id (+ (var-get booking-counter) u1))
      (photographer-info (unwrap! (get-photographer photographer) err-not-found))
      (total-cost (* (get hourly-rate photographer-info) duration-hours))
    )
    (asserts! (is-eq (get availability-status photographer-info) "available") err-already-booked)
    (map-set booking-sessions
      { booking-id: booking-id }
      {
        property-address: property-address,
        client: tx-sender,
        photographer: photographer,
        session-date: session-date,
        duration-hours: duration-hours,
        total-cost: total-cost,
        status: "scheduled",
        created-at: stacks-block-height
      }
    )
    (map-set photographers
      { photographer-id: photographer }
      (merge photographer-info {
        availability-status: "busy",
        total-bookings: (+ (get total-bookings photographer-info) u1)
      })
    )
    (var-set booking-counter booking-id)
    (ok booking-id)
  )
)

(define-public (complete-session (booking-id uint))
  (let
    (
      (booking (unwrap! (get-booking booking-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get photographer booking)) err-unauthorized)
    (asserts! (is-eq (get status booking) "scheduled") err-invalid-status)
    (map-set booking-sessions
      { booking-id: booking-id }
      (merge booking { status: "completed" })
    )
    (map-set photographers
      { photographer-id: (get photographer booking) }
      (merge (unwrap-panic (get-photographer (get photographer booking))) {
        availability-status: "available"
      })
    )
    (ok true)
  )
)

(define-public (submit-deliverables (booking-id uint) (total-photos uint) (virtual-tour-included bool) (metadata-hash (string-ascii 64)))
  (let
    (
      (booking (unwrap! (get-booking booking-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get photographer booking)) err-unauthorized)
    (asserts! (is-eq (get status booking) "completed") err-invalid-status)
    (map-set photo-deliverables
      { booking-id: booking-id }
      {
        total-photos: total-photos,
        virtual-tour-included: virtual-tour-included,
        delivery-date: (some stacks-block-height),
        client-approved: false,
        metadata-hash: (some metadata-hash)
      }
    )
    (map-set booking-sessions
      { booking-id: booking-id }
      (merge booking { status: "delivered" })
    )
    (ok true)
  )
)

(define-public (approve-deliverables (booking-id uint) (rating uint))
  (let
    (
      (booking (unwrap! (get-booking booking-id) err-not-found))
      (deliverables (unwrap! (get-deliverables booking-id) err-not-found))
      (photographer-info (unwrap! (get-photographer (get photographer booking)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get client booking)) err-unauthorized)
    (asserts! (is-eq (get status booking) "delivered") err-invalid-status)
    (asserts! (<= rating u5) err-invalid-status)
    (map-set photo-deliverables
      { booking-id: booking-id }
      (merge deliverables { client-approved: true })
    )
    (map-set booking-sessions
      { booking-id: booking-id }
      (merge booking { status: "approved" })
    )
    (map-set photographers
      { photographer-id: (get photographer booking) }
      (merge photographer-info { rating: rating })
    )
    (ok true)
  )
)
