;; title: electric_generator_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Electric Generator Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-INVALID-DURATION u400)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var total-generators uint u0)
(define-data-var total-rentals uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map generators
  { generator-id: uint }
  {
    owner: principal,
    model: (string-ascii 50),
    power-output: uint,
    daily-rate: uint,
    available: bool,
    created-at: uint
  }
)

(define-map rentals
  { rental-id: uint }
  {
    generator-id: uint,
    renter: principal,
    start-block: uint,
    duration-blocks: uint,
    total-cost: uint,
    active: bool
  }
)

(define-map owner-generators
  { owner: principal }
  { generator-ids: (list 100 uint) }
)

(define-map renter-history
  { renter: principal }
  { rental-ids: (list 100 uint) }
)

(define-public (register-generator (model (string-ascii 50)) (power-output uint) (daily-rate uint))
  (let
    (
      (gen-id (var-get total-generators))
    )
    (map-set generators
      { generator-id: gen-id }
      {
        owner: tx-sender,
        model: model,
        power-output: power-output,
        daily-rate: daily-rate,
        available: true,
        created-at: burn-block-height
      }
    )
    (var-set total-generators (+ gen-id u1))
    (ok gen-id)
  )
)

(define-public (rent-generator (generator-id uint) (duration-blocks uint))
  (let
    (
      (generator (map-get? generators { generator-id: generator-id }))
      (rental-id (var-get total-rentals))
      (daily-blocks u144)
      (gen-unwrapped (unwrap! generator (err ERR-NOT-FOUND)))
      (days (/ duration-blocks daily-blocks))
      (cost (if (> duration-blocks u0) (* days (get daily-rate gen-unwrapped)) u0))
    )
    (asserts! (get available gen-unwrapped) (err ERR-ALREADY-RENTED))
    (asserts! (> duration-blocks u0) (err ERR-INVALID-DURATION))
    (map-set rentals
      { rental-id: rental-id }
      {
        generator-id: generator-id,
        renter: tx-sender,
        start-block: burn-block-height,
        duration-blocks: duration-blocks,
        total-cost: cost,
        active: true
      }
    )
    (map-set generators
      { generator-id: generator-id }
      (merge gen-unwrapped { available: false })
    )
    (var-set total-rentals (+ rental-id u1))
    (ok rental-id)
  )
)

(define-public (return-generator (rental-id uint))
  (let
    (
      (rental (map-get? rentals { rental-id: rental-id }))
      (gen-id (get generator-id (unwrap! rental (err ERR-NOT-FOUND))))
      (generator (map-get? generators { generator-id: gen-id }))
    )
    (asserts! (is-eq (get renter (unwrap! rental (err ERR-NOT-FOUND))) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set rentals
      { rental-id: rental-id }
      (merge (unwrap! rental (err ERR-NOT-FOUND)) { active: false })
    )
    (map-set generators
      { generator-id: gen-id }
      (merge (unwrap! generator (err ERR-NOT-FOUND)) { available: true })
    )
    (ok true)
  )
)

(define-public (update-daily-rate (generator-id uint) (new-rate uint))
  (let
    (
      (generator (map-get? generators { generator-id: generator-id }))
    )
    (asserts! (is-some generator) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap! generator (err ERR-NOT-FOUND))) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set generators
      { generator-id: generator-id }
      (merge (unwrap! generator (err ERR-NOT-FOUND)) { daily-rate: new-rate })
    )
    (ok true)
  )
)

(define-read-only (get-generator (generator-id uint))
  (map-get? generators { generator-id: generator-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (get-stats)
  {
    total-generators: (var-get total-generators),
    total-rentals: (var-get total-rentals),
    current-block: burn-block-height
  }
)
