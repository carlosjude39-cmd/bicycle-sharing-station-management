;; title: bicycle_sharing_station_management
;; version: 1.0.0
;; summary: Smart contract for Bicycle Sharing Station Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INSUFFICIENT-BIKES u402)
(define-constant ERR-STATION-FULL u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-STATION-CLOSED u405)

(define-data-var next-station-id uint u0)
(define-data-var next-bike-id uint u0)
(define-data-var total-revenue uint u0)

(define-map stations
  { station-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    capacity: uint,
    available-bikes: uint,
    is-active: bool,
    created-at: uint,
    manager: principal
  }
)

(define-map bikes
  { bike-id: uint }
  {
    station-id: uint,
    is-available: bool,
    condition: (string-ascii 50),
    last-maintenance: uint,
    rental-count: uint
  }
)

(define-map rentals
  { rental-id: uint }
  {
    bike-id: uint,
    renter: principal,
    station-from: uint,
    station-to: (optional uint),
    rental-start: uint,
    rental-end: (optional uint),
    cost: uint,
    is-active: bool
  }
)

(define-map station-managers
  { station-id: uint }
  { manager: principal }
)

(define-map rental-counter
  { renter: principal }
  { total-rentals: uint }
)

(define-private (is-station-manager (station-id uint))
  (match (map-get? stations { station-id: station-id })
    station (is-eq (get manager station) tx-sender)
    false
  )
)

(define-private (get-next-station-id)
  (let ((current-id (var-get next-station-id)))
    (var-set next-station-id (+ current-id u1))
    current-id
  )
)

(define-private (get-next-bike-id)
  (let ((current-id (var-get next-bike-id)))
    (var-set next-bike-id (+ current-id u1))
    current-id
  )
)

(define-public (create-station (name (string-ascii 100)) (location (string-ascii 200)) (capacity uint))
  (let ((station-id (get-next-station-id)))
    (map-insert stations
      { station-id: station-id }
      {
        name: name,
        location: location,
        capacity: capacity,
        available-bikes: u0,
        is-active: true,
        created-at: burn-block-height,
        manager: tx-sender
      }
    )
    (ok station-id)
  )
)

(define-public (add-bike-to-station (station-id uint) (condition (string-ascii 50)))
  (if (not (is-station-manager station-id))
    (err ERR-UNAUTHORIZED)
    (match (map-get? stations { station-id: station-id })
      station
        (if (>= (get available-bikes station) (get capacity station))
          (err ERR-STATION-FULL)
          (let ((bike-id (get-next-bike-id)))
            (map-insert bikes
              { bike-id: bike-id }
              {
                station-id: station-id,
                is-available: true,
                condition: condition,
                last-maintenance: burn-block-height,
                rental-count: u0
              }
            )
            (map-set stations
              { station-id: station-id }
              (merge station { available-bikes: (+ (get available-bikes station) u1) })
            )
            (ok bike-id)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rent-bike (bike-id uint) (return-station-id uint))
  (match (map-get? bikes { bike-id: bike-id })
    bike
      (if (not (get is-available bike))
        (err ERR-INSUFFICIENT-BIKES)
        (let (
          (rental-id (+ (var-get next-bike-id) (var-get next-station-id)))
          (rental-cost u500)
          (current-rentals (default-to u0 (get total-rentals (map-get? rental-counter { renter: tx-sender }))))
          )
          (map-insert rentals
            { rental-id: rental-id }
            {
              bike-id: bike-id,
              renter: tx-sender,
              station-from: (get station-id bike),
              station-to: (some return-station-id),
              rental-start: burn-block-height,
              rental-end: none,
              cost: rental-cost,
              is-active: true
            }
          )
          (map-set bikes
            { bike-id: bike-id }
            (merge bike { is-available: false, rental-count: (+ (get rental-count bike) u1) })
          )
          (map-set rental-counter
            { renter: tx-sender }
            { total-rentals: (+ current-rentals u1) }
          )
          (var-set total-revenue (+ (var-get total-revenue) rental-cost))
          (ok rental-id)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (return-bike (rental-id uint) (station-id uint))
  (match (map-get? rentals { rental-id: rental-id })
    rental
      (if (not (get is-active rental))
        (err ERR-INVALID-INPUT)
        (let ((bike-id (get bike-id rental)))
          (match (map-get? bikes { bike-id: bike-id })
            bike
              (begin
                (map-set rentals
                  { rental-id: rental-id }
                  (merge rental {
                    station-to: (some station-id),
                    rental-end: (some burn-block-height),
                    is-active: false
                  })
                )
                (map-set bikes
                  { bike-id: bike-id }
                  (merge bike { is-available: true })
                )
                (ok true)
              )
            (err ERR-NOT-FOUND)
          )
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-bike-condition (bike-id uint) (condition (string-ascii 50)))
  (match (map-get? bikes { bike-id: bike-id })
    bike
      (let ((station-id (get station-id bike)))
        (if (not (is-station-manager station-id))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set bikes
              { bike-id: bike-id }
              (merge bike { condition: condition, last-maintenance: burn-block-height })
            )
            (ok true)
          )
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-station-info (station-id uint))
  (map-get? stations { station-id: station-id })
)

(define-read-only (get-bike-info (bike-id uint))
  (map-get? bikes { bike-id: bike-id })
)

(define-read-only (get-rental-info (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (get-renter-total-rentals (renter principal))
  (default-to u0 (get total-rentals (map-get? rental-counter { renter: renter })))
)
