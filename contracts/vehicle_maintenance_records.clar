;; title: vehicle_maintenance_records
;; version: 1.0.0
;; summary: Smart contract for Vehicle Maintenance Records

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-MAINTENANCE-OVERDUE (err u422))

(define-data-var next-vehicle-id uint u0)
(define-data-var next-record-id uint u0)

(define-map vehicles
  { vehicle-id: uint }
  {
    owner: principal,
    vin: (string-ascii 17),
    make: (string-ascii 50),
    model: (string-ascii 50),
    year: uint,
    mileage: uint,
    created-at: uint,
    last-service-mileage: uint
  }
)

(define-map maintenance-records
  { record-id: uint }
  {
    vehicle-id: uint,
    service-type: (string-ascii 100),
    mileage: uint,
    cost: uint,
    service-provider: (string-ascii 100),
    notes: (string-ascii 500),
    completed-at: uint,
    next-service-mileage: uint
  }
)

(define-map vehicle-maintenance-history
  { vehicle-id: uint }
  { record-ids: (list 100 uint) }
)

(define-map next-service-dates
  { vehicle-id: uint }
  {
    next-mileage: uint,
    last-checked: uint
  }
)

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-vehicle-owner (vehicle-id uint))
  (match (map-get? vehicles { vehicle-id: vehicle-id })
    vehicle (is-eq tx-sender (get owner vehicle))
    false
  )
)

(define-public (register-vehicle (vin (string-ascii 17)) (make (string-ascii 50)) (model (string-ascii 50)) (year uint) (initial-mileage uint))
  (let ((vehicle-id (var-get next-vehicle-id)))
    (if (map-insert vehicles
      { vehicle-id: vehicle-id }
      {
        owner: tx-sender,
        vin: vin,
        make: make,
        model: model,
        year: year,
        mileage: initial-mileage,
        created-at: burn-block-height,
        last-service-mileage: initial-mileage
      }
    )
      (begin
        (var-set next-vehicle-id (+ vehicle-id u1))
        (map-insert next-service-dates { vehicle-id: vehicle-id } { next-mileage: (+ initial-mileage u5000), last-checked: burn-block-height })
        (ok vehicle-id)
      )
      ERR-ALREADY-EXISTS
    )
  )
)

(define-public (add-maintenance-record (vehicle-id uint) (service-type (string-ascii 100)) (mileage uint) (cost uint) (service-provider (string-ascii 100)) (notes (string-ascii 500)) (next-service-mileage uint))
  (if (not (is-vehicle-owner vehicle-id))
    ERR-UNAUTHORIZED
    (let ((record-id (var-get next-record-id)))
      (if (map-insert maintenance-records
        { record-id: record-id }
        {
          vehicle-id: vehicle-id,
          service-type: service-type,
          mileage: mileage,
          cost: cost,
          service-provider: service-provider,
          notes: notes,
          completed-at: burn-block-height,
          next-service-mileage: next-service-mileage
        }
      )
        (begin
          (var-set next-record-id (+ record-id u1))
          (map-set next-service-dates { vehicle-id: vehicle-id } { next-mileage: next-service-mileage, last-checked: burn-block-height })
          (ok record-id)
        )
        ERR-INVALID-INPUT
      )
    )
  )
)

(define-public (update-vehicle-mileage (vehicle-id uint) (new-mileage uint))
  (if (not (is-vehicle-owner vehicle-id))
    ERR-UNAUTHORIZED
    (match (map-get? vehicles { vehicle-id: vehicle-id })
      vehicle
        (begin
          (map-set vehicles { vehicle-id: vehicle-id } (merge vehicle { mileage: new-mileage }))
          (ok true)
        )
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-vehicle-info (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-maintenance-record (record-id uint))
  (map-get? maintenance-records { record-id: record-id })
)

(define-read-only (is-maintenance-due (vehicle-id uint) (current-mileage uint))
  (match (map-get? next-service-dates { vehicle-id: vehicle-id })
    schedule
      (>= current-mileage (get next-mileage schedule))
    false
  )
)

(define-read-only (get-next-service-info (vehicle-id uint))
  (map-get? next-service-dates { vehicle-id: vehicle-id })
)
