;; title: band_tour_management_registry
;; version: 1.0.0
;; summary: Smart contract for Band Tour Management Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-DATE u400)
(define-constant ERR-TOUR-EXISTS u409)
(define-constant ERR-VENUE-FULL u412)

;; Data structures
(define-map tours
  { tour-id: uint }
  {
    band-name: (string-ascii 100),
    start-date: uint,
    end-date: uint,
    manager: principal,
    total-venues: uint,
    created-at: uint
  }
)

(define-map tour-venues
  { tour-id: uint, venue-index: uint }
  {
    venue-name: (string-ascii 100),
    city: (string-ascii 50),
    date: uint,
    capacity: uint,
    booked-tickets: uint,
    status: (string-ascii 20)
  }
)

(define-map tour-managers
  { manager: principal }
  {
    total-tours: uint,
    reputation-score: uint,
    last-updated: uint
  }
)

(define-data-var next-tour-id uint u0)
(define-data-var contract-owner principal tx-sender)

;; Register a new tour
(define-public (register-tour
  (band-name (string-ascii 100))
  (start-date uint)
  (end-date uint)
  (total-venues uint))
  (let ((tour-id (var-get next-tour-id)))
    (asserts! (< start-date end-date) (err ERR-INVALID-DATE))
    (asserts! (> total-venues u0) (err ERR-INVALID-DATE))
    (asserts! (is-none (map-get? tours { tour-id: tour-id })) (err ERR-TOUR-EXISTS))
    (map-set tours
      { tour-id: tour-id }
      {
        band-name: band-name,
        start-date: start-date,
        end-date: end-date,
        manager: tx-sender,
        total-venues: total-venues,
        created-at: burn-block-height
      }
    )
    (map-set tour-managers
      { manager: tx-sender }
      {
        total-tours: (+ u1 (default-to u0 (get total-tours (map-get? tour-managers { manager: tx-sender })))),
        reputation-score: u100,
        last-updated: burn-block-height
      }
    )
    (var-set next-tour-id (+ tour-id u1))
    (ok tour-id)
  )
)

;; Add venue to tour
(define-public (add-venue
  (tour-id uint)
  (venue-index uint)
  (venue-name (string-ascii 100))
  (city (string-ascii 50))
  (date uint)
  (capacity uint))
  (let ((tour-data (map-get? tours { tour-id: tour-id })))
    (asserts! (is-some tour-data) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get manager (unwrap! tour-data (err ERR-NOT-FOUND))) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (< venue-index (get total-venues (unwrap! tour-data (err ERR-NOT-FOUND)))) (err ERR-VENUE-FULL))
    (map-set tour-venues
      { tour-id: tour-id, venue-index: venue-index }
      {
        venue-name: venue-name,
        city: city,
        date: date,
        capacity: capacity,
        booked-tickets: u0,
        status: "scheduled"
      }
    )
    (ok true)
  )
)

;; Book tickets at venue
(define-public (book-tickets
  (tour-id uint)
  (venue-index uint)
  (num-tickets uint))
  (let ((venue (map-get? tour-venues { tour-id: tour-id, venue-index: venue-index })))
    (asserts! (is-some venue) (err ERR-NOT-FOUND))
    (let ((venue-data (unwrap! venue (err ERR-NOT-FOUND))))
      (asserts! (<= (+ (get booked-tickets venue-data) num-tickets) (get capacity venue-data)) (err ERR-VENUE-FULL))
      (map-set tour-venues
        { tour-id: tour-id, venue-index: venue-index }
        (merge venue-data { booked-tickets: (+ (get booked-tickets venue-data) num-tickets) })
      )
      (ok true)
    )
  )
)

;; Query tour details
(define-read-only (get-tour (tour-id uint))
  (map-get? tours { tour-id: tour-id })
)

;; Query venue details
(define-read-only (get-venue (tour-id uint) (venue-index uint))
  (map-get? tour-venues { tour-id: tour-id, venue-index: venue-index })
)

;; Query manager stats
(define-read-only (get-manager-stats (manager principal))
  (map-get? tour-managers { manager: manager })
)

;; Complete tour
(define-public (complete-tour (tour-id uint))
  (let ((tour-data (map-get? tours { tour-id: tour-id })))
    (asserts! (is-some tour-data) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get manager (unwrap! tour-data (err ERR-NOT-FOUND))) tx-sender) (err ERR-UNAUTHORIZED))
    (ok true)
  )
)
