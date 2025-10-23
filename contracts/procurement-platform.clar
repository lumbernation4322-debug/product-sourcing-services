(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))

(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-ascii 100),
    country: (string-ascii 50),
    verified: bool,
    quality-score: uint,
    added-by: principal
  }
)

(define-map sourcing-requests
  { request-id: uint }
  {
    client: principal,
    product-category: (string-ascii 50),
    quantity: uint,
    target-price: uint,
    status: (string-ascii 20),
    assigned-supplier: uint
  }
)

(define-map logistics-records
  { request-id: uint }
  {
    shipping-method: (string-ascii 50),
    origin-port: (string-ascii 50),
    destination-port: (string-ascii 50),
    estimated-delivery: uint,
    coordinator: principal
  }
)

(define-data-var supplier-nonce uint u0)
(define-data-var request-nonce uint u0)

(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-request (request-id uint))
  (map-get? sourcing-requests { request-id: request-id })
)

(define-read-only (get-logistics (request-id uint))
  (map-get? logistics-records { request-id: request-id })
)

(define-public (add-supplier (name (string-ascii 100)) (country (string-ascii 50)) (quality-score uint))
  (let
    (
      (new-id (+ (var-get supplier-nonce) u1))
    )
    (map-set suppliers
      { supplier-id: new-id }
      {
        name: name,
        country: country,
        verified: false,
        quality-score: quality-score,
        added-by: tx-sender
      }
    )
    (var-set supplier-nonce new-id)
    (ok new-id)
  )
)

(define-public (verify-supplier (supplier-id uint))
  (let
    (
      (supplier (unwrap! (map-get? suppliers { supplier-id: supplier-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { verified: true })
    )
    (ok true)
  )
)

(define-public (create-sourcing-request (product-category (string-ascii 50)) (quantity uint) (target-price uint))
  (let
    (
      (new-id (+ (var-get request-nonce) u1))
    )
    (map-set sourcing-requests
      { request-id: new-id }
      {
        client: tx-sender,
        product-category: product-category,
        quantity: quantity,
        target-price: target-price,
        status: "open",
        assigned-supplier: u0
      }
    )
    (var-set request-nonce new-id)
    (ok new-id)
  )
)

(define-public (assign-supplier (request-id uint) (supplier-id uint))
  (let
    (
      (request (unwrap! (map-get? sourcing-requests { request-id: request-id }) err-not-found))
      (supplier (unwrap! (map-get? suppliers { supplier-id: supplier-id }) err-not-found))
    )
    (asserts! (get verified supplier) err-invalid-status)
    (map-set sourcing-requests
      { request-id: request-id }
      (merge request { assigned-supplier: supplier-id, status: "assigned" })
    )
    (ok true)
  )
)

(define-public (coordinate-logistics (request-id uint) (shipping-method (string-ascii 50)) (origin-port (string-ascii 50)) (destination-port (string-ascii 50)) (estimated-delivery uint))
  (let
    (
      (request (unwrap! (map-get? sourcing-requests { request-id: request-id }) err-not-found))
    )
    (map-set logistics-records
      { request-id: request-id }
      {
        shipping-method: shipping-method,
        origin-port: origin-port,
        destination-port: destination-port,
        estimated-delivery: estimated-delivery,
        coordinator: tx-sender
      }
    )
    (ok true)
  )
)

