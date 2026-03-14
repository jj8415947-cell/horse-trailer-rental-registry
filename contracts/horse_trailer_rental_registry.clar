;; title: horse_trailer_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Horse Trailer Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-INVALID-DATES u400)
(define-constant ERR-INSUFFICIENT-DEPOSIT u402)

(define-constant MIN-DEPOSIT-USD u10000)
(define-constant RENTAL-PRICE-PER-DAY u5000)

(define-data-var next-trailer-id uint u1)
(define-data-var next-rental-id uint u1)

(define-map trailers
  { trailer-id: uint }
  {
    owner: principal,
    make-model: (string-ascii 100),
    capacity: uint,
    condition: (string-ascii 50),
    created-at: uint,
    active: bool
  }
)

(define-map rentals
  { rental-id: uint }
  {
    trailer-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    deposit-amount: uint,
    status: (string-ascii 20)
  }
)

(define-map trailer-availability
  { trailer-id: uint }
  {
    is-available: bool,
    current-renter: (optional principal)
  }
)

(define-public (register-trailer (make-model (string-ascii 100)) (capacity uint) (condition (string-ascii 50)))
  (let
    (
      (trailer-id (var-get next-trailer-id))
    )
    (map-set trailers
      { trailer-id: trailer-id }
      {
        owner: tx-sender,
        make-model: make-model,
        capacity: capacity,
        condition: condition,
        created-at: burn-block-height,
        active: true
      }
    )
    (map-set trailer-availability
      { trailer-id: trailer-id }
      {
        is-available: true,
        current-renter: none
      }
    )
    (var-set next-trailer-id (+ trailer-id u1))
    (ok trailer-id)
  )
)

(define-public (create-rental (trailer-id uint) (start-block uint) (end-block uint) (deposit-amount uint))
  (let
    (
      (trailer (map-get? trailers { trailer-id: trailer-id }))
      (availability (map-get? trailer-availability { trailer-id: trailer-id }))
      (rental-id (var-get next-rental-id))
    )
    (if (is-none trailer)
      (err ERR-NOT-FOUND)
      (if (>= start-block end-block)
        (err ERR-INVALID-DATES)
        (if (< deposit-amount MIN-DEPOSIT-USD)
          (err ERR-INSUFFICIENT-DEPOSIT)
          (if (and (is-some availability) (not (get is-available (unwrap-panic availability))))
            (err ERR-ALREADY-RENTED)
            (begin
              (map-set rentals
                { rental-id: rental-id }
                {
                  trailer-id: trailer-id,
                  renter: tx-sender,
                  start-block: start-block,
                  end-block: end-block,
                  deposit-amount: deposit-amount,
                  status: "active"
                }
              )
              (map-set trailer-availability
                { trailer-id: trailer-id }
                {
                  is-available: false,
                  current-renter: (some tx-sender)
                }
              )
              (var-set next-rental-id (+ rental-id u1))
              (ok rental-id)
            )
          )
        )
      )
    )
  )
)

(define-public (complete-rental (rental-id uint))
  (let
    (
      (rental (map-get? rentals { rental-id: rental-id }))
    )
    (if (is-none rental)
      (err ERR-NOT-FOUND)
      (let
        (
          (rental-data (unwrap-panic rental))
          (trailer-id (get trailer-id rental-data))
        )
        (if (not (is-eq (get renter rental-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set rentals
              { rental-id: rental-id }
              (merge rental-data { status: "completed" })
            )
            (map-set trailer-availability
              { trailer-id: trailer-id }
              {
                is-available: true,
                current-renter: none
              }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (deactivate-trailer (trailer-id uint))
  (let
    (
      (trailer (map-get? trailers { trailer-id: trailer-id }))
    )
    (if (is-none trailer)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic trailer)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set trailers
            { trailer-id: trailer-id }
            (merge (unwrap-panic trailer) { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-trailer (trailer-id uint))
  (map-get? trailers { trailer-id: trailer-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (is-trailer-available (trailer-id uint))
  (map-get? trailer-availability { trailer-id: trailer-id })
)
