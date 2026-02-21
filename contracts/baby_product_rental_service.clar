;; title: baby_product_rental_service
;; version: 1.0.0
;; summary: Smart contract for Baby Product Rental Service

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-RENTAL u400)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-INSUFFICIENT-DEPOSIT u402)

(define-data-var rental-counter uint u0)
(define-data-var service-fee uint u500)

(define-map products
  { product-id: uint }
  { name: (string-ascii 50), category: (string-ascii 20), daily-rate: uint, available: bool }
)

(define-map rentals
  { rental-id: uint }
  { customer: principal, product-id: uint, start-block: uint, end-block: uint, deposit: uint, active: bool }
)

(define-map customer-rentals
  { customer: principal }
  { rental-ids: (list 50 uint) }
)

(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (calculate-rental-cost (daily-rate uint) (days uint))
  (let ((base-cost (* daily-rate days)))
    (+ base-cost (/ base-cost u100))
  )
)

(define-public (add-product (product-id uint) (name (string-ascii 50)) (category (string-ascii 20)) (daily-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set products
      { product-id: product-id }
      { name: name, category: category, daily-rate: daily-rate, available: true }
    )
    (ok true)
  )
)

(define-public (start-rental (product-id uint) (days uint) (deposit uint))
  (let (
    (product (unwrap! (get-product product-id) (err ERR-NOT-FOUND)))
    (rental-id (+ (var-get rental-counter) u1))
    (end-block (+ burn-block-height (* days u144)))
    (expected-cost (calculate-rental-cost (get daily-rate product) days))
  )
    (asserts! (get available product) (err ERR-INVALID-RENTAL))
    (asserts! (>= deposit expected-cost) (err ERR-INSUFFICIENT-DEPOSIT))
    (map-set rentals
      { rental-id: rental-id }
      { customer: tx-sender, product-id: product-id, start-block: burn-block-height, end-block: end-block, deposit: deposit, active: true }
    )
    (map-set products
      { product-id: product-id }
      (merge product { available: false })
    )
    (var-set rental-counter rental-id)
    (ok rental-id)
  )
)

(define-public (end-rental (rental-id uint))
  (let (
    (rental (unwrap! (map-get? rentals { rental-id: rental-id }) (err ERR-NOT-FOUND)))
    (product-id (get product-id rental))
    (product (unwrap! (get-product product-id) (err ERR-NOT-FOUND)))
  )
    (asserts! (is-eq tx-sender (get customer rental)) (err ERR-UNAUTHORIZED))
    (asserts! (get active rental) (err ERR-INVALID-RENTAL))
    (map-set rentals
      { rental-id: rental-id }
      (merge rental { active: false })
    )
    (map-set products
      { product-id: product-id }
      (merge product { available: true })
    )
    (ok true)
  )
)

(define-public (update-daily-rate (product-id uint) (new-rate uint))
  (let (
    (product (unwrap! (get-product product-id) (err ERR-NOT-FOUND)))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set products
      { product-id: product-id }
      (merge product { daily-rate: new-rate })
    )
    (ok true)
  )
)

(define-public (set-service-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (var-set service-fee new-fee)
    (ok true)
  )
)
