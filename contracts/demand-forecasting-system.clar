;; Demand Forecasting System Contract
;; Predictive analytics for hotel inventory based on occupancy patterns and booking data

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-INVALID-PARAMS (err u202))
(define-constant ERR-UNAUTHORIZED (err u203))

;; Data Variables
(define-data-var next-forecast-id uint u1)
(define-data-var forecasting-active bool true)

;; Data Maps
;; Occupancy data tracking
(define-map occupancy-data
  { hotel-id: uint, date: uint }
  {
    room-count: uint,
    occupied-rooms: uint,
    occupancy-rate: uint,
    guest-count: uint,
    average-stay: uint,
    revenue-per-room: uint,
    seasonal-factor: uint
  }
)

;; Booking patterns analysis
(define-map booking-patterns
  uint ;; hotel-id
  {
    advance-booking-days: uint,
    cancellation-rate: uint,
    peak-season-months: (list 12 uint),
    business-vs-leisure: uint,
    repeat-guest-rate: uint,
    average-group-size: uint,
    booking-channel-mix: (list 5 uint)
  }
)

;; Demand forecasts
(define-map demand-forecasts
  uint ;; forecast-id
  {
    hotel-id: uint,
    supply-category: (string-ascii 32),
    forecast-date: uint,
    predicted-demand: uint,
    confidence-level: uint,
    seasonal-adjustment: uint,
    occupancy-factor: uint,
    trend-factor: uint,
    created-at: uint
  }
)

;; Historical consumption patterns
(define-map consumption-history
  { hotel-id: uint, item-type: (string-ascii 32), period: uint }
  {
    total-consumption: uint,
    per-guest-usage: uint,
    per-room-usage: uint,
    cost-per-unit: uint,
    waste-percentage: uint,
    quality-incidents: uint
  }
)

;; Seasonal trends tracking
(define-map seasonal-trends
  { hotel-id: uint, month: uint }
  {
    occupancy-multiplier: uint,
    demand-multiplier: uint,
    cost-multiplier: uint,
    supply-lead-time: uint,
    special-events: uint,
    weather-impact: uint
  }
)

;; Stock optimization parameters
(define-map stock-optimization
  { hotel-id: uint, item-category: (string-ascii 32) }
  {
    optimal-stock-level: uint,
    reorder-point: uint,
    safety-stock: uint,
    order-quantity: uint,
    supplier-lead-time: uint,
    holding-cost: uint,
    shortage-cost: uint
  }
)

;; Authorization
(define-map authorized-analysts principal bool)

;; Private Functions
(define-private (is-authorized (caller principal))
  (or 
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? authorized-analysts caller))
  )
)

(define-private (get-next-forecast-id)
  (let ((current-id (var-get next-forecast-id)))
    (var-set next-forecast-id (+ current-id u1))
    current-id
  )
)

(define-private (calculate-demand-forecast 
  (base-demand uint) 
  (occupancy-rate uint) 
  (seasonal-factor uint)
)
  (let (
    (occupancy-adjusted (* base-demand (/ occupancy-rate u100)))
    (seasonal-adjusted (* occupancy-adjusted (/ seasonal-factor u100)))
  )
    seasonal-adjusted
  )
)

(define-private (calculate-safety-stock 
  (average-demand uint) 
  (lead-time uint) 
  (demand-variability uint)
)
  (* (+ average-demand (* lead-time demand-variability)) u2)
)

;; Public Functions

;; Record occupancy data
(define-public (record-occupancy-data
  (hotel-id uint)
  (date uint)
  (room-count uint)
  (occupied-rooms uint)
  (guest-count uint)
  (revenue-per-room uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (> room-count u0) (<= occupied-rooms room-count)) ERR-INVALID-PARAMS)
    
    (let ((occupancy-rate (/ (* occupied-rooms u100) room-count)))
      (map-set occupancy-data
        { hotel-id: hotel-id, date: date }
        {
          room-count: room-count,
          occupied-rooms: occupied-rooms,
          occupancy-rate: occupancy-rate,
          guest-count: guest-count,
          average-stay: (if (> occupied-rooms u0) (/ guest-count occupied-rooms) u1),
          revenue-per-room: revenue-per-room,
          seasonal-factor: u100
        }
      )
      
      (ok true)
    )
  )
)

;; Update booking patterns
(define-public (update-booking-patterns
  (hotel-id uint)
  (advance-booking-days uint)
  (cancellation-rate uint)
  (business-vs-leisure uint)
  (repeat-guest-rate uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (<= cancellation-rate u100) ERR-INVALID-PARAMS)
    
    (map-set booking-patterns hotel-id {
      advance-booking-days: advance-booking-days,
      cancellation-rate: cancellation-rate,
      peak-season-months: (list u6 u7 u8 u12),
      business-vs-leisure: business-vs-leisure,
      repeat-guest-rate: repeat-guest-rate,
      average-group-size: u2,
      booking-channel-mix: (list u30 u25 u20 u15 u10)
    })
    
    (ok true)
  )
)

;; Generate demand forecast
(define-public (generate-demand-forecast
  (hotel-id uint)
  (supply-category (string-ascii 32))
  (target-date uint)
  (base-demand uint)
  (occupancy-factor uint)
)
  (let ((forecast-id (get-next-forecast-id)))
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> base-demand u0) ERR-INVALID-PARAMS)
    
    (let (
      (predicted-demand (calculate-demand-forecast base-demand occupancy-factor u100))
      (confidence (if (> occupancy-factor u75) u85 u70))
    )
      (map-set demand-forecasts forecast-id {
        hotel-id: hotel-id,
        supply-category: supply-category,
        forecast-date: target-date,
        predicted-demand: predicted-demand,
        confidence-level: confidence,
        seasonal-adjustment: u100,
        occupancy-factor: occupancy-factor,
        trend-factor: u100,
        created-at: burn-block-height
      })
      
      (ok forecast-id)
    )
  )
)

;; Record consumption history
(define-public (record-consumption
  (hotel-id uint)
  (item-type (string-ascii 32))
  (period uint)
  (total-consumption uint)
  (guest-count uint)
  (cost-per-unit uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (> total-consumption u0) (> guest-count u0)) ERR-INVALID-PARAMS)
    
    (map-set consumption-history
      { hotel-id: hotel-id, item-type: item-type, period: period }
      {
        total-consumption: total-consumption,
        per-guest-usage: (/ total-consumption guest-count),
        per-room-usage: (/ total-consumption u100),
        cost-per-unit: cost-per-unit,
        waste-percentage: u5,
        quality-incidents: u0
      }
    )
    
    (ok true)
  )
)

;; Set seasonal trends
(define-public (set-seasonal-trends
  (hotel-id uint)
  (month uint)
  (occupancy-multiplier uint)
  (demand-multiplier uint)
  (supply-lead-time uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (<= month u12) (> month u0)) ERR-INVALID-PARAMS)
    
    (map-set seasonal-trends
      { hotel-id: hotel-id, month: month }
      {
        occupancy-multiplier: occupancy-multiplier,
        demand-multiplier: demand-multiplier,
        cost-multiplier: u100,
        supply-lead-time: supply-lead-time,
        special-events: u0,
        weather-impact: u100
      }
    )
    
    (ok true)
  )
)

;; Optimize stock levels
(define-public (optimize-stock-levels
  (hotel-id uint)
  (item-category (string-ascii 32))
  (current-demand uint)
  (lead-time uint)
  (holding-cost uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> current-demand u0) ERR-INVALID-PARAMS)
    
    (let (
      (safety-stock (calculate-safety-stock current-demand lead-time u10))
      (reorder-point (+ (* current-demand lead-time) safety-stock))
      (optimal-stock (* current-demand u30))
    )
      (map-set stock-optimization
        { hotel-id: hotel-id, item-category: item-category }
        {
          optimal-stock-level: optimal-stock,
          reorder-point: reorder-point,
          safety-stock: safety-stock,
          order-quantity: (* current-demand u7),
          supplier-lead-time: lead-time,
          holding-cost: holding-cost,
          shortage-cost: (* holding-cost u5)
        }
      )
      
      (ok true)
    )
  )
)

;; Authorize analyst
(define-public (authorize-analyst (analyst principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set authorized-analysts analyst true)
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-occupancy-data (hotel-id uint) (date uint))
  (map-get? occupancy-data { hotel-id: hotel-id, date: date })
)

(define-read-only (get-demand-forecast (forecast-id uint))
  (map-get? demand-forecasts forecast-id)
)

(define-read-only (get-booking-patterns (hotel-id uint))
  (map-get? booking-patterns hotel-id)
)

(define-read-only (get-consumption-history (hotel-id uint) (item-type (string-ascii 32)) (period uint))
  (map-get? consumption-history { hotel-id: hotel-id, item-type: item-type, period: period })
)

(define-read-only (get-stock-optimization (hotel-id uint) (item-category (string-ascii 32)))
  (map-get? stock-optimization { hotel-id: hotel-id, item-category: item-category })
)

(define-read-only (calculate-predicted-demand (hotel-id uint) (base-demand uint) (occupancy-rate uint))
  (ok (calculate-demand-forecast base-demand occupancy-rate u100))
)

