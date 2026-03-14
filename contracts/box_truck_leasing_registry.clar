;; title: box_truck_leasing_registry
;; version: 1.0.0
;; summary: Smart contract for Box Truck Leasing Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LEASE u422)
(define-constant CONTRACT-OWNER tx-sender)

(define-map trucks { truck-id: uint } {
  owner: principal,
  make: (string-ascii 50),
  model: (string-ascii 50),
  year: uint,
  mileage: uint,
  daily-rate: uint,
  available: bool,
  created-at: uint
})

(define-map leases { lease-id: uint } {
  truck-id: uint,
  lessee: principal,
  start-block: uint,
  end-block: uint,
  total-cost: uint,
  status: (string-ascii 20),
  created-at: uint
})

(define-data-var next-truck-id uint u1)
(define-data-var next-lease-id uint u1)
(define-data-var total-trucks uint u0)
(define-data-var total-leases uint u0)

(define-public (register-truck (make (string-ascii 50)) (model (string-ascii 50)) (year uint) (daily-rate uint))
  (let ((truck-id (var-get next-truck-id)))
    (map-set trucks { truck-id: truck-id } {
      owner: tx-sender,
      make: make,
      model: model,
      year: year,
      mileage: u0,
      daily-rate: daily-rate,
      available: true,
      created-at: burn-block-height
    })
    (var-set next-truck-id (+ truck-id u1))
    (var-set total-trucks (+ (var-get total-trucks) u1))
    (ok truck-id)
  )
)

(define-public (create-lease (truck-id uint) (duration-blocks uint) (lessee principal))
  (let ((truck-option (map-get? trucks { truck-id: truck-id })))
    (if (is-none truck-option)
      (err ERR-NOT-FOUND)
      (let ((truck-data (unwrap-panic truck-option))
            (lease-id (var-get next-lease-id))
            (cost (/ (* (get daily-rate (unwrap-panic truck-option)) duration-blocks) u288)))
        (asserts! (get available truck-data) (err ERR-INVALID-LEASE))
        (asserts! (is-eq (get owner truck-data) tx-sender) (err ERR-UNAUTHORIZED))
        (map-set leases { lease-id: lease-id } {
          truck-id: truck-id,
          lessee: lessee,
          start-block: burn-block-height,
          end-block: (+ burn-block-height duration-blocks),
          total-cost: cost,
          status: "active",
          created-at: burn-block-height
        })
        (map-set trucks { truck-id: truck-id } (merge truck-data { available: false }))
        (var-set next-lease-id (+ lease-id u1))
        (var-set total-leases (+ (var-get total-leases) u1))
        (ok lease-id)
      )
    )
  )
)

(define-public (end-lease (lease-id uint))
  (match (map-get? leases { lease-id: lease-id })
    lease-data
      (let ((truck-id (get truck-id lease-data)))
        (asserts! (>= burn-block-height (get end-block lease-data)) (err ERR-INVALID-LEASE))
        (map-set leases { lease-id: lease-id } (merge lease-data { status: "completed" }))
        (match (map-get? trucks { truck-id: truck-id })
          truck-data
            (begin
              (map-set trucks { truck-id: truck-id } (merge truck-data { available: true }))
              (ok true)
            )
          (ok true)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-truck-mileage (truck-id uint) (new-mileage uint))
  (match (map-get? trucks { truck-id: truck-id })
    truck-data
      (begin
        (asserts! (is-eq (get owner truck-data) tx-sender) (err ERR-UNAUTHORIZED))
        (map-set trucks { truck-id: truck-id } (merge truck-data { mileage: new-mileage }))
        (ok true)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-truck (truck-id uint))
  (map-get? trucks { truck-id: truck-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (get-registry-stats)
  (ok {
    total-trucks: (var-get total-trucks),
    total-leases: (var-get total-leases),
    next-truck-id: (var-get next-truck-id),
    next-lease-id: (var-get next-lease-id)
  })
)
