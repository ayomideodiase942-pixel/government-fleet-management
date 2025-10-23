;; Government Fleet Management System
;; Manages vehicle acquisition, maintenance scheduling, fuel tracking, and disposal

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-vehicle-exists (err u101))
(define-constant err-vehicle-not-found (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-unauthorized (err u104))

(define-map vehicles
  { vehicle-id: uint }
  {
    vin: (string-ascii 17),
    make-model: (string-utf8 100),
    year: uint,
    acquisition-date: uint,
    status: (string-ascii 20),
    department: (string-utf8 50),
    mileage: uint,
    manager: principal
  }
)

(define-map maintenance-records
  { vehicle-id: uint, record-id: uint }
  {
    service-date: uint,
    service-type: (string-utf8 100),
    cost: uint,
    next-service: uint,
    technician: (string-utf8 50)
  }
)

(define-map fuel-logs
  { vehicle-id: uint, log-id: uint }
  {
    date: uint,
    gallons: uint,
    cost: uint,
    odometer: uint,
    fuel-type: (string-ascii 20)
  }
)

(define-data-var vehicle-nonce uint u0)
(define-data-var maintenance-nonce uint u0)
(define-data-var fuel-nonce uint u0)

(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-maintenance-record (vehicle-id uint) (record-id uint))
  (map-get? maintenance-records { vehicle-id: vehicle-id, record-id: record-id })
)

(define-read-only (get-fuel-log (vehicle-id uint) (log-id uint))
  (map-get? fuel-logs { vehicle-id: vehicle-id, log-id: log-id })
)

(define-public (register-vehicle 
  (vin (string-ascii 17))
  (make-model (string-utf8 100))
  (year uint)
  (department (string-utf8 50))
  (manager principal))
  (let
    ((vehicle-id (+ (var-get vehicle-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? vehicles { vehicle-id: vehicle-id })) err-vehicle-exists)
    (map-set vehicles
      { vehicle-id: vehicle-id }
      {
        vin: vin,
        make-model: make-model,
        year: year,
        acquisition-date: stacks-block-height,
        status: "active",
        department: department,
        mileage: u0,
        manager: manager
      }
    )
    (var-set vehicle-nonce vehicle-id)
    (ok vehicle-id)
  )
)

(define-public (add-maintenance-record
  (vehicle-id uint)
  (service-type (string-utf8 100))
  (cost uint)
  (next-service uint)
  (technician (string-utf8 50)))
  (let
    ((vehicle (unwrap! (get-vehicle vehicle-id) err-vehicle-not-found))
     (record-id (+ (var-get maintenance-nonce) u1)))
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get manager vehicle))) err-unauthorized)
    (map-set maintenance-records
      { vehicle-id: vehicle-id, record-id: record-id }
      {
        service-date: stacks-block-height,
        service-type: service-type,
        cost: cost,
        next-service: next-service,
        technician: technician
      }
    )
    (var-set maintenance-nonce record-id)
    (ok record-id)
  )
)

(define-public (log-fuel-transaction
  (vehicle-id uint)
  (gallons uint)
  (cost uint)
  (odometer uint)
  (fuel-type (string-ascii 20)))
  (let
    ((vehicle (unwrap! (get-vehicle vehicle-id) err-vehicle-not-found))
     (log-id (+ (var-get fuel-nonce) u1)))
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get manager vehicle))) err-unauthorized)
    (map-set fuel-logs
      { vehicle-id: vehicle-id, log-id: log-id }
      {
        date: stacks-block-height,
        gallons: gallons,
        cost: cost,
        odometer: odometer,
        fuel-type: fuel-type
      }
    )
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle { mileage: odometer })
    )
    (var-set fuel-nonce log-id)
    (ok log-id)
  )
)

(define-public (update-vehicle-status (vehicle-id uint) (new-status (string-ascii 20)))
  (let
    ((vehicle (unwrap! (get-vehicle vehicle-id) err-vehicle-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle { status: new-status })
    )
    (ok true)
  )
)

(define-public (transfer-vehicle (vehicle-id uint) (new-manager principal))
  (let
    ((vehicle (unwrap! (get-vehicle vehicle-id) err-vehicle-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle { manager: new-manager })
    )
    (ok true)
  )
)

