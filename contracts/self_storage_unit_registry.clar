;; title: self_storage_unit_registry
;; version: 1.0.0
;; summary: Smart contract for Self Storage Unit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-UNIT-OCCUPIED u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-LEASE-ACTIVE u423)

(define-constant CONTRACT-OWNER tx-sender)

(define-map storage-units
  {unit-id: uint}
  {owner: principal, tenant: (optional principal), size-sqft: uint, monthly-rate: uint, occupied: bool, lease-start: uint, lease-end: uint, created-at: uint}
)

(define-map unit-history
  {unit-id: uint, event-id: uint}
  {event-type: (string-ascii 20), timestamp: uint, actor: principal}
)

(define-data-var next-unit-id uint u1)
(define-data-var total-units uint u0)

(define-public (register-storage-unit (size-sqft uint) (monthly-rate uint))
  (let
    (
      (unit-id (var-get next-unit-id))
    )
    (asserts! (> size-sqft u0) (err ERR-INVALID-INPUT))
    (asserts! (> monthly-rate u0) (err ERR-INVALID-INPUT))
    (map-set storage-units
      {unit-id: unit-id}
      {owner: tx-sender, tenant: none, size-sqft: size-sqft, monthly-rate: monthly-rate, occupied: false, lease-start: u0, lease-end: u0, created-at: burn-block-height}
    )
    (var-set next-unit-id (+ unit-id u1))
    (var-set total-units (+ (var-get total-units) u1))
    (ok unit-id)
  )
)

(define-public (lease-storage-unit (unit-id uint) (tenant principal) (lease-months uint))
  (let
    (
      (unit (map-get? storage-units {unit-id: unit-id}))
    )
    (asserts! (is-some unit) (err ERR-NOT-FOUND))
    (asserts! (> lease-months u0) (err ERR-INVALID-INPUT))
    (let
      (
        (unit-data (unwrap! unit (err ERR-NOT-FOUND)))
      )
      (asserts! (is-eq (get owner unit-data) tx-sender) (err ERR-UNAUTHORIZED))
      (asserts! (not (get occupied unit-data)) (err ERR-UNIT-OCCUPIED))
      (map-set storage-units
        {unit-id: unit-id}
        (merge unit-data
          {tenant: (some tenant), occupied: true, lease-start: burn-block-height, lease-end: (+ burn-block-height (* lease-months u2628000))}
        )
      )
      (ok true)
    )
  )
)

(define-public (terminate-lease (unit-id uint))
  (let
    (
      (unit (map-get? storage-units {unit-id: unit-id}))
    )
    (asserts! (is-some unit) (err ERR-NOT-FOUND))
    (let
      (
        (unit-data (unwrap! unit (err ERR-NOT-FOUND)))
      )
      (asserts! (is-eq (get owner unit-data) tx-sender) (err ERR-UNAUTHORIZED))
      (asserts! (get occupied unit-data) (err ERR-LEASE-ACTIVE))
      (map-set storage-units
        {unit-id: unit-id}
        (merge unit-data
          {tenant: none, occupied: false, lease-start: u0, lease-end: u0}
        )
      )
      (ok true)
    )
  )
)

(define-public (update-monthly-rate (unit-id uint) (new-rate uint))
  (let
    (
      (unit (map-get? storage-units {unit-id: unit-id}))
    )
    (asserts! (is-some unit) (err ERR-NOT-FOUND))
    (asserts! (> new-rate u0) (err ERR-INVALID-INPUT))
    (let
      (
        (unit-data (unwrap! unit (err ERR-NOT-FOUND)))
      )
      (asserts! (is-eq (get owner unit-data) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set storage-units
        {unit-id: unit-id}
        (merge unit-data {monthly-rate: new-rate})
      )
      (ok true)
    )
  )
)

(define-read-only (get-unit-details (unit-id uint))
  (map-get? storage-units {unit-id: unit-id})
)

(define-read-only (get-occupied-units)
  (var-get total-units)
)

(define-read-only (is-unit-available (unit-id uint))
  (let
    (
      (unit (map-get? storage-units {unit-id: unit-id}))
    )
    (if (is-some unit)
      (ok (not (get occupied (unwrap-panic unit))))
      (err ERR-NOT-FOUND)
    )
  )
)
