;; Digital Carpool School Events - Core Transportation Coordination

(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-RIDE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-CAPACITY (err u102))
(define-constant ERR-EVENT-NOT-FOUND (err u103))
(define-constant ERR-ALREADY-MATCHED (err u104))

(define-map events
  { event-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    location: (string-ascii 200),
    event-time: uint,
    active: bool
  })

(define-map ride-offers
  { ride-id: uint }
  {
    driver: principal,
    event-id: uint,
    pickup-location: (string-ascii 200),
    departure-time: uint,
    available-seats: uint,
    total-capacity: uint,
    emergency-contact: (string-ascii 50),
    verified: bool
  })

(define-map ride-matches
  { match-id: uint }
  {
    ride-id: uint,
    passenger: principal,
    pickup-confirmed: bool,
    emergency-contact: (string-ascii 50)
  })

(define-data-var next-event-id uint u1)
(define-data-var next-ride-id uint u1)
(define-data-var next-match-id uint u1)

(define-public (create-event (title (string-ascii 100)) (location (string-ascii 200)) (event-time uint))
  (let ((event-id (var-get next-event-id)))
    (map-set events
      { event-id: event-id }
      {
        organizer: tx-sender,
        title: title,
        location: location,
        event-time: event-time,
        active: true
      })
    (var-set next-event-id (+ event-id u1))
    (ok event-id)))

(define-public (offer-ride (event-id uint) (pickup-location (string-ascii 200))
                          (departure-time uint) (capacity uint) (emergency-contact (string-ascii 50)))
  (let ((ride-id (var-get next-ride-id)))
    (asserts! (is-some (map-get? events { event-id: event-id })) ERR-EVENT-NOT-FOUND)
    (asserts! (> capacity u0) ERR-INVALID-CAPACITY)
    (map-set ride-offers
      { ride-id: ride-id }
      {
        driver: tx-sender,
        event-id: event-id,
        pickup-location: pickup-location,
        departure-time: departure-time,
        available-seats: capacity,
        total-capacity: capacity,
        emergency-contact: emergency-contact,
        verified: false
      })
    (var-set next-ride-id (+ ride-id u1))
    (ok ride-id)))

(define-public (request-ride-match (ride-id uint) (emergency-contact (string-ascii 50)))
  (let ((ride (unwrap! (map-get? ride-offers { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
        (match-id (var-get next-match-id)))
    (asserts! (> (get available-seats ride) u0) ERR-INVALID-CAPACITY)
    (asserts! (not (is-eq tx-sender (get driver ride))) ERR-NOT-AUTHORIZED)
    (map-set ride-matches
      { match-id: match-id }
      {
        ride-id: ride-id,
        passenger: tx-sender,
        pickup-confirmed: false,
        emergency-contact: emergency-contact
      })
    (map-set ride-offers
      { ride-id: ride-id }
      (merge ride { available-seats: (- (get available-seats ride) u1) }))
    (var-set next-match-id (+ match-id u1))
    (ok match-id)))

(define-public (confirm-pickup (match-id uint))
  (let ((ride-match (unwrap! (map-get? ride-matches { match-id: match-id }) ERR-RIDE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get passenger ride-match)) ERR-NOT-AUTHORIZED)
    (map-set ride-matches
      { match-id: match-id }
      (merge ride-match { pickup-confirmed: true }))
    (ok true)))

(define-public (verify-driver (ride-id uint))
  (let ((ride (unwrap! (map-get? ride-offers { ride-id: ride-id }) ERR-RIDE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get driver ride)) ERR-NOT-AUTHORIZED)
    (map-set ride-offers
      { ride-id: ride-id }
      (merge ride { verified: true }))
    (ok true)))

(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id }))

(define-read-only (get-ride-offer (ride-id uint))
  (map-get? ride-offers { ride-id: ride-id }))

(define-read-only (get-ride-match (match-id uint))
  (map-get? ride-matches { match-id: match-id }))

(define-read-only (get-available-rides (event-id uint))
  (ok event-id))
