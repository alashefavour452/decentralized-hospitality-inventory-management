;; Hotel Supply Coordinator Contract
;; Manages hotel supply chains including linens, amenities, and procurement optimization

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PARAMS (err u102))
(define-constant ERR-UNAUTHORIZED (err u103))
(define-constant ERR-INSUFFICIENT-STOCK (err u104))
(define-constant ERR-HOTEL-EXISTS (err u105))

;; Data Variables
(define-data-var next-hotel-id uint u1)
(define-data-var next-supply-id uint u1)
(define-data-var next-order-id uint u1)

;; Data Maps
;; Hotel registration and profile management
(define-map hotels
  uint ;; hotel-id
  {
    name: (string-ascii 64),
    wallet-address: principal,
    room-count: uint,
    occupancy-rate: uint,
    service-level: (string-ascii 16),
    location: (string-ascii 64),
    is-active: bool,
    joined-at: uint
  }
)

;; Supply inventory tracking
(define-map supply-inventory
  uint ;; supply-id
  {
    hotel-id: uint,
    supply-type: (string-ascii 32),
    item-name: (string-ascii 64),
    current-stock: uint,
    min-threshold: uint,
    max-capacity: uint,
    unit-cost: uint,
    supplier-id: uint,
    last-restocked: uint,
    usage-rate: uint,
    quality-grade: (string-ascii 16)
  }
)

;; Linen service management
(define-map linen-services
  { hotel-id: uint, linen-type: (string-ascii 32) }
  {
    total-inventory: uint,
    clean-inventory: uint,
    dirty-inventory: uint,
    in-service: uint,
    cleaning-cycle: uint,
    replacement-rate: uint,
    last-audit: uint
  }
)

;; Amenity usage tracking
(define-map amenity-usage
  { hotel-id: uint, amenity-type: (string-ascii 32) }
  {
    daily-consumption: uint,
    weekly-average: uint,
    seasonal-multiplier: uint,
    guest-satisfaction: uint,
    cost-per-unit: uint,
    preferred-supplier: uint
  }
)

;; Procurement orders
(define-map procurement-orders
  uint ;; order-id
  {
    hotel-id: uint,
    supplier-id: uint,
    supply-type: (string-ascii 32),
    quantity-ordered: uint,
    unit-price: uint,
    total-cost: uint,
    order-date: uint,
    expected-delivery: uint,
    order-status: (string-ascii 16),
    priority-level: (string-ascii 16)
  }
)

;; Supplier management
(define-map suppliers
  uint ;; supplier-id
  {
    name: (string-ascii 64),
    wallet-address: principal,
    specialty: (string-ascii 32),
    reliability-score: uint,
    delivery-time: uint,
    cost-rating: uint,
    quality-rating: uint,
    is-approved: bool
  }
)

;; Authorization
(define-map authorized-managers principal bool)

;; Private Functions
(define-private (is-authorized (caller principal))
  (or 
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? authorized-managers caller))
  )
)

(define-private (get-next-hotel-id)
  (let ((current-id (var-get next-hotel-id)))
    (var-set next-hotel-id (+ current-id u1))
    current-id
  )
)

(define-private (get-next-supply-id)
  (let ((current-id (var-get next-supply-id)))
    (var-set next-supply-id (+ current-id u1))
    current-id
  )
)

(define-private (get-next-order-id)
  (let ((current-id (var-get next-order-id)))
    (var-set next-order-id (+ current-id u1))
    current-id
  )
)

(define-private (calculate-reorder-quantity (current-stock uint) (min-threshold uint) (max-capacity uint))
  (if (< current-stock min-threshold)
    (- max-capacity current-stock)
    u0
  )
)

;; Public Functions

;; Register new hotel
(define-public (register-hotel 
  (name (string-ascii 64))
  (room-count uint)
  (service-level (string-ascii 16))
  (location (string-ascii 64))
)
  (let ((hotel-id (get-next-hotel-id)))
    (asserts! (> room-count u0) ERR-INVALID-PARAMS)
    
    (map-set hotels hotel-id {
      name: name,
      wallet-address: tx-sender,
      room-count: room-count,
      occupancy-rate: u75,
      service-level: service-level,
      location: location,
      is-active: true,
      joined-at: burn-block-height
    })
    
    (ok hotel-id)
  )
)

;; Add supply item to inventory
(define-public (add-supply-item
  (hotel-id uint)
  (supply-type (string-ascii 32))
  (item-name (string-ascii 64))
  (current-stock uint)
  (min-threshold uint)
  (max-capacity uint)
  (unit-cost uint)
  (supplier-id uint)
)
  (let ((supply-id (get-next-supply-id)))
    (asserts! (is-some (map-get? hotels hotel-id)) ERR-NOT-FOUND)
    (asserts! (> max-capacity min-threshold) ERR-INVALID-PARAMS)
    
    (map-set supply-inventory supply-id {
      hotel-id: hotel-id,
      supply-type: supply-type,
      item-name: item-name,
      current-stock: current-stock,
      min-threshold: min-threshold,
      max-capacity: max-capacity,
      unit-cost: unit-cost,
      supplier-id: supplier-id,
      last-restocked: burn-block-height,
      usage-rate: u10,
      quality-grade: "standard"
    })
    
    (ok supply-id)
  )
)

;; Update linen service status
(define-public (update-linen-service
  (hotel-id uint)
  (linen-type (string-ascii 32))
  (clean-count uint)
  (dirty-count uint)
  (in-service-count uint)
)
  (begin
    (asserts! (is-some (map-get? hotels hotel-id)) ERR-NOT-FOUND)
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    
    (map-set linen-services 
      { hotel-id: hotel-id, linen-type: linen-type }
      {
        total-inventory: (+ (+ clean-count dirty-count) in-service-count),
        clean-inventory: clean-count,
        dirty-inventory: dirty-count,
        in-service: in-service-count,
        cleaning-cycle: u24,
        replacement-rate: u5,
        last-audit: burn-block-height
      }
    )
    
    (ok true)
  )
)

;; Track amenity usage
(define-public (track-amenity-usage
  (hotel-id uint)
  (amenity-type (string-ascii 32))
  (daily-consumption uint)
  (guest-satisfaction uint)
  (cost-per-unit uint)
)
  (begin
    (asserts! (is-some (map-get? hotels hotel-id)) ERR-NOT-FOUND)
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    
    (map-set amenity-usage
      { hotel-id: hotel-id, amenity-type: amenity-type }
      {
        daily-consumption: daily-consumption,
        weekly-average: (* daily-consumption u7),
        seasonal-multiplier: u100,
        guest-satisfaction: guest-satisfaction,
        cost-per-unit: cost-per-unit,
        preferred-supplier: u1
      }
    )
    
    (ok true)
  )
)

;; Create procurement order
(define-public (create-procurement-order
  (hotel-id uint)
  (supplier-id uint)
  (supply-type (string-ascii 32))
  (quantity uint)
  (unit-price uint)
  (priority (string-ascii 16))
)
  (let ((order-id (get-next-order-id)))
    (asserts! (is-some (map-get? hotels hotel-id)) ERR-NOT-FOUND)
    (asserts! (> quantity u0) ERR-INVALID-PARAMS)
    
    (map-set procurement-orders order-id {
      hotel-id: hotel-id,
      supplier-id: supplier-id,
      supply-type: supply-type,
      quantity-ordered: quantity,
      unit-price: unit-price,
      total-cost: (* quantity unit-price),
      order-date: burn-block-height,
      expected-delivery: (+ burn-block-height u144),
      order-status: "pending",
      priority-level: priority
    })
    
    (ok order-id)
  )
)

;; Update supply stock
(define-public (update-supply-stock (supply-id uint) (new-stock uint))
  (let ((supply (map-get? supply-inventory supply-id)))
    (asserts! (is-some supply) ERR-NOT-FOUND)
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    
    (let ((supply-data (unwrap-panic supply)))
      (map-set supply-inventory supply-id
        (merge supply-data {
          current-stock: new-stock,
          last-restocked: burn-block-height
        })
      )
      
      (ok true)
    )
  )
)

;; Register supplier
(define-public (register-supplier
  (name (string-ascii 64))
  (specialty (string-ascii 32))
  (delivery-time uint)
)
  (let ((supplier-id (var-get next-supply-id)))
    (var-set next-supply-id (+ supplier-id u1))
    
    (map-set suppliers supplier-id {
      name: name,
      wallet-address: tx-sender,
      specialty: specialty,
      reliability-score: u80,
      delivery-time: delivery-time,
      cost-rating: u75,
      quality-rating: u80,
      is-approved: true
    })
    
    (ok supplier-id)
  )
)

;; Authorize manager
(define-public (authorize-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set authorized-managers manager true)
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-hotel (hotel-id uint))
  (map-get? hotels hotel-id)
)

(define-read-only (get-supply-inventory (supply-id uint))
  (map-get? supply-inventory supply-id)
)

(define-read-only (get-linen-status (hotel-id uint) (linen-type (string-ascii 32)))
  (map-get? linen-services { hotel-id: hotel-id, linen-type: linen-type })
)

(define-read-only (get-amenity-usage (hotel-id uint) (amenity-type (string-ascii 32)))
  (map-get? amenity-usage { hotel-id: hotel-id, amenity-type: amenity-type })
)

(define-read-only (get-procurement-order (order-id uint))
  (map-get? procurement-orders order-id)
)

(define-read-only (check-reorder-needed (supply-id uint))
  (match (map-get? supply-inventory supply-id)
    supply-data
    (ok (< (get current-stock supply-data) (get min-threshold supply-data)))
    ERR-NOT-FOUND
  )
)

