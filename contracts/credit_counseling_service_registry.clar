;; title: credit_counseling_service_registry
;; version: 1.0.0
;; summary: Smart contract for Credit Counseling Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-NOT-VERIFIED u403)

(define-data-var service-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map services
  { service-id: uint }
  {
    name: (string-ascii 100),
    provider-principal: principal,
    address: (string-ascii 200),
    phone: (string-ascii 20),
    is-verified: bool,
    created-at: uint,
    updated-at: uint,
    certification-number: (string-ascii 50)
  }
)

(define-map service-ratings
  { service-id: uint }
  {
    total-ratings: uint,
    average-score: uint,
    last-updated: uint
  }
)

(define-map registered-providers
  { provider: principal }
  {
    service-ids: (list 50 uint),
    registration-date: uint,
    is-active: bool
  }
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-service-rating (service-id uint))
  (map-get? service-ratings { service-id: service-id })
)

(define-read-only (is-verified-service (service-id uint))
  (match (map-get? services { service-id: service-id })
    service (ok (get is-verified service))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-service
  (name (string-ascii 100))
  (address (string-ascii 200))
  (phone (string-ascii 20))
  (certification-number (string-ascii 50))
)
  (let
    (
      (new-service-id (+ (var-get service-counter) u1))
      (current-height burn-block-height)
    )
    (asserts! (> (len name) u0) (err ERR-INVALID-INPUT))
    (asserts! (> (len address) u0) (err ERR-INVALID-INPUT))
    (map-set services
      { service-id: new-service-id }
      {
        name: name,
        provider-principal: tx-sender,
        address: address,
        phone: phone,
        is-verified: false,
        created-at: current-height,
        updated-at: current-height,
        certification-number: certification-number
      }
    )
    (var-set service-counter new-service-id)
    (ok new-service-id)
  )
)

(define-public (verify-service (service-id uint))
  (let
    (
      (current-service (map-get? services { service-id: service-id }))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some current-service) (err ERR-NOT-FOUND))
    (let
      (
        (service (unwrap! current-service (err ERR-NOT-FOUND)))
      )
      (map-set services
        { service-id: service-id }
        (merge service { is-verified: true, updated-at: burn-block-height })
      )
      (ok true)
    )
  )
)

(define-public (update-service-rating
  (service-id uint)
  (new-score uint)
)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (<= new-score u100) (err ERR-INVALID-INPUT))
    (asserts! (is-some (map-get? services { service-id: service-id })) (err ERR-NOT-FOUND))
    (let
      (
        (existing-rating (map-get? service-ratings { service-id: service-id }))
      )
      (match existing-rating
        rating
        (let
          (
            (total (get total-ratings rating))
            (new-average (/ (+ (get average-score rating) new-score) u2))
          )
          (map-set service-ratings
            { service-id: service-id }
            {
              total-ratings: (+ total u1),
              average-score: new-average,
              last-updated: burn-block-height
            }
          )
          (ok true)
        )
        (begin
          (map-set service-ratings
            { service-id: service-id }
            {
              total-ratings: u1,
              average-score: new-score,
              last-updated: burn-block-height
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (let
    (
      (current-service (map-get? services { service-id: service-id }))
    )
    (asserts! (is-some current-service) (err ERR-NOT-FOUND))
    (let
      (
        (service (unwrap! current-service (err ERR-NOT-FOUND)))
      )
      (asserts! (is-eq tx-sender (get provider-principal service)) (err ERR-UNAUTHORIZED))
      (map-set services
        { service-id: service-id }
        (merge service { is-verified: false, updated-at: burn-block-height })
      )
      (ok true)
    )
  )
)
