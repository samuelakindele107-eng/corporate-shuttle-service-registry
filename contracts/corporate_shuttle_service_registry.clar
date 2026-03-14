;; title: corporate_shuttle_service_registry
;; version: 1.0.0
;; summary: Smart contract for Corporate Shuttle Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var registry-count uint u0)
(define-data-var service-fee uint u1000)

(define-map shuttles
  { service-id: uint }
  {
    name: (string-ascii 100),
    operator: principal,
    capacity: uint,
    route: (string-ascii 200),
    is-active: bool,
    created-at: uint,
    updated-at: uint
  }
)

(define-map bookings
  { booking-id: uint }
  {
    service-id: uint,
    passenger: principal,
    seats-reserved: uint,
    booking-date: uint,
    status: (string-ascii 20)
  }
)

(define-map operator-shuttles
  { operator: principal }
  { shuttle-ids: (list 50 uint) }
)

(define-read-only (get-shuttle (service-id uint))
  (map-get? shuttles { service-id: service-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-registry-count)
  (ok (var-get registry-count))
)

(define-public (register-shuttle
  (name (string-ascii 100))
  (capacity uint)
  (route (string-ascii 200))
)
  (let ((service-id (var-get registry-count)))
    (if (and (> capacity u0) (> (len route) u0))
      (begin
        (map-set shuttles
          { service-id: service-id }
          {
            name: name,
            operator: tx-sender,
            capacity: capacity,
            route: route,
            is-active: true,
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (var-set registry-count (+ service-id u1))
        (ok service-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (deactivate-shuttle (service-id uint))
  (match (map-get? shuttles { service-id: service-id })
    shuttle-data
      (if (is-eq (get operator shuttle-data) tx-sender)
        (begin
          (map-set shuttles
            { service-id: service-id }
            (merge shuttle-data { is-active: false, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (book-shuttle
  (service-id uint)
  (seats uint)
)
  (match (map-get? shuttles { service-id: service-id })
    shuttle-data
      (if (and (get is-active shuttle-data) (>= (get capacity shuttle-data) seats) (> seats u0))
        (let ((booking-id (var-get registry-count)))
          (map-set bookings
            { booking-id: booking-id }
            {
              service-id: service-id,
              passenger: tx-sender,
              seats-reserved: seats,
              booking-date: burn-block-height,
              status: "confirmed"
            }
          )
          (var-set registry-count (+ booking-id u1))
          (ok booking-id)
        )
        (err ERR-INVALID-INPUT)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (cancel-booking (booking-id uint))
  (match (map-get? bookings { booking-id: booking-id })
    booking-data
      (if (is-eq (get passenger booking-data) tx-sender)
        (begin
          (map-set bookings
            { booking-id: booking-id }
            (merge booking-data { status: "cancelled" })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)
