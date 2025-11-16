
;; Facility Platform for Entertainment Real Estate Consulting
;; Manages site selection, lease negotiation, build-out coordination, and operations planning

(define-constant ERR-NOT-AUTHORIZED (err u101))
(define-constant ERR-FACILITY-NOT-FOUND (err u102))
(define-constant ERR-INVALID-PRICE (err u103))
(define-constant ERR-LEASE-EXISTS (err u104))
(define-constant ERR-INVALID-STATUS (err u105))

(define-data-var facility-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map facilities
  { facility-id: uint }
  {
    location: (string-ascii 256),
    owner: principal,
    price: uint,
    capacity: uint,
    status: (string-ascii 32),
    created-at: uint
  }
)

(define-map leases
  { facility-id: uint, tenant: principal }
  {
    lease-term: uint,
    monthly-rent: uint,
    start-date: uint,
    build-out-budget: uint,
    status: (string-ascii 32)
  }
)

(define-map operations
  { facility-id: uint }
  {
    manager: principal,
    maintenance-budget: uint,
    occupancy-rate: uint,
    last-updated: uint
  }
)

(define-public (register-facility (location (string-ascii 256)) (price uint) (capacity uint))
  (let ((new-id (+ (var-get facility-counter) u1)))
    (begin
      (map-set facilities
        { facility-id: new-id }
        {
          location: location,
          owner: tx-sender,
          price: price,
          capacity: capacity,
          status: "available",
          created-at: u0
        }
      )
      (var-set facility-counter new-id)
      (ok new-id)
    )
  )
)

(define-public (negotiate-lease (facility-id uint) (tenant principal) (monthly-rent uint) (term uint) (build-out uint))
  (match (map-get? facilities { facility-id: facility-id })
    facility
    (if (is-eq (get owner facility) tx-sender)
      (begin
        (map-set leases
          { facility-id: facility-id, tenant: tenant }
          {
            lease-term: term,
            monthly-rent: monthly-rent,
            start-date: u0,
            build-out-budget: build-out,
            status: "negotiated"
          }
        )
        (map-set facilities
          { facility-id: facility-id }
          (merge facility { status: "leased" })
        )
        (ok true)
      )
      ERR-NOT-AUTHORIZED
    )
    ERR-FACILITY-NOT-FOUND
  )
)

(define-public (set-operations-plan (facility-id uint) (manager principal) (maint-budget uint) (occupancy uint))
  (match (map-get? facilities { facility-id: facility-id })
    facility
    (if (is-eq (get owner facility) tx-sender)
      (begin
        (map-set operations
          { facility-id: facility-id }
          {
            manager: manager,
            maintenance-budget: maint-budget,
            occupancy-rate: occupancy,
            last-updated: u0
          }
        )
        (ok true)
      )
      ERR-NOT-AUTHORIZED
    )
    ERR-FACILITY-NOT-FOUND
  )
)

(define-public (update-lease-status (facility-id uint) (tenant principal) (new-status (string-ascii 32)))
  (match (map-get? leases { facility-id: facility-id, tenant: tenant })
    lease
    (match (map-get? facilities { facility-id: facility-id })
      facility
      (if (is-eq (get owner facility) tx-sender)
        (begin
          (map-set leases
            { facility-id: facility-id, tenant: tenant }
            (merge lease { status: new-status })
          )
          (ok true)
        )
        ERR-NOT-AUTHORIZED
      )
      ERR-FACILITY-NOT-FOUND
    )
    ERR-FACILITY-NOT-FOUND
  )
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-lease-details (facility-id uint) (tenant principal))
  (map-get? leases { facility-id: facility-id, tenant: tenant })
)

(define-read-only (get-operations-plan (facility-id uint))
  (map-get? operations { facility-id: facility-id })
)

(define-read-only (get-total-facilities)
  (var-get facility-counter)
)

