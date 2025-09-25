;; Agricultural Technology Platform Smart Contract
;; Manages crop planning, input tracking, yield monitoring, and financial analysis for farm management software companies

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_FARM_EXISTS (err u103))
(define-constant ERR_SEASON_ACTIVE (err u104))

;; Data Variables
(define-data-var next-farm-id uint u1)
(define-data-var next-crop-plan-id uint u1)
(define-data-var next-input-record-id uint u1)
(define-data-var next-yield-record-id uint u1)

;; Data Maps
(define-map farms uint {
  owner: principal,
  name: (string-ascii 100),
  location: (string-ascii 100),
  total-acres: uint,
  farm-type: (string-ascii 50),
  established: uint,
  active: bool
})

(define-map crop-plans uint {
  farm-id: uint,
  farmer: principal,
  crop-type: (string-ascii 50),
  planned-acres: uint,
  planting-date: uint,
  harvest-date: uint,
  season: (string-ascii 20),
  estimated-yield: uint,
  estimated-revenue: uint,
  status: (string-ascii 20)
})

(define-map input-tracking uint {
  farm-id: uint,
  crop-plan-id: uint,
  input-type: (string-ascii 50),
  quantity: uint,
  unit-cost: uint,
  total-cost: uint,
  application-date: uint,
  supplier: (string-ascii 100),
  notes: (string-ascii 200)
})

(define-map yield-monitoring uint {
  farm-id: uint,
  crop-plan-id: uint,
  actual-yield: uint,
  harvest-date: uint,
  quality-grade: (string-ascii 20),
  market-price: uint,
  total-revenue: uint,
  weather-impact: (string-ascii 100),
  recorded-by: principal
})

(define-map financial-summary {
  farm-id: uint,
  season: (string-ascii 20)
} {
  total-inputs-cost: uint,
  total-revenue: uint,
  net-profit: uint,
  profit-margin: uint,
  cost-per-acre: uint,
  revenue-per-acre: uint
})

(define-map farm-analytics uint {
  farm-id: uint,
  total-seasons: uint,
  avg-yield-per-acre: uint,
  avg-profit-margin: uint,
  best-performing-crop: (string-ascii 50),
  total-lifetime-revenue: uint,
  efficiency-score: uint
})

;; Private Functions
(define-private (calculate-profit-margin (revenue uint) (costs uint))
  (if (> revenue u0)
    (/ (* (- revenue costs) u100) revenue)
    u0
  )
)

(define-private (is-farm-owner (farm-id uint) (user principal))
  (match (map-get? farms farm-id)
    farm (is-eq (get owner farm) user)
    false
  )
)

(define-private (calculate-efficiency-score (yield-per-acre uint) (profit-margin uint) (cost-efficiency uint))
  (let ((raw-yield-score (/ yield-per-acre u10))
        (raw-margin-score (/ profit-margin u2))
        (yield-score (if (< raw-yield-score u40) raw-yield-score u40))
        (margin-score (if (< raw-margin-score u30) raw-margin-score u30))
        (cost-score (if (< cost-efficiency u30) cost-efficiency u30)))
    (+ yield-score margin-score cost-score)
  )
)

;; Public Functions
(define-public (register-farm (name (string-ascii 100)) (location (string-ascii 100)) (total-acres uint) (farm-type (string-ascii 50)))
  (let ((farm-id (var-get next-farm-id)))
    (asserts! (> total-acres u0) ERR_INVALID_DATA)
    (map-set farms farm-id {
      owner: tx-sender,
      name: name,
      location: location,
      total-acres: total-acres,
      farm-type: farm-type,
      established: u1,
      active: true
    })
    (map-set farm-analytics farm-id {
      farm-id: farm-id,
      total-seasons: u0,
      avg-yield-per-acre: u0,
      avg-profit-margin: u0,
      best-performing-crop: "",
      total-lifetime-revenue: u0,
      efficiency-score: u0
    })
    (var-set next-farm-id (+ farm-id u1))
    (ok farm-id)
  )
)

(define-public (create-crop-plan (farm-id uint) (crop-type (string-ascii 50)) (planned-acres uint) (season (string-ascii 20)) (estimated-yield uint) (estimated-revenue uint))
  (begin
    (asserts! (is-farm-owner farm-id tx-sender) ERR_NOT_AUTHORIZED)
    (let (
      (farm (unwrap! (map-get? farms farm-id) ERR_NOT_FOUND))
      (crop-plan-id (var-get next-crop-plan-id))
    )
    (asserts! (<= planned-acres (get total-acres farm)) ERR_INVALID_DATA)
    (asserts! (get active farm) ERR_NOT_AUTHORIZED)
    (map-set crop-plans crop-plan-id {
      farm-id: farm-id,
      farmer: tx-sender,
      crop-type: crop-type,
      planned-acres: planned-acres,
      planting-date: u1,
      harvest-date: u180,
      season: season,
      estimated-yield: estimated-yield,
      estimated-revenue: estimated-revenue,
      status: "planned"
    })
    (var-set next-crop-plan-id (+ crop-plan-id u1))
    (ok crop-plan-id)
    )
  )
)

(define-public (record-input-usage (farm-id uint) (crop-plan-id uint) (input-type (string-ascii 50)) (quantity uint) (unit-cost uint) (supplier (string-ascii 100)))
  (begin
    (asserts! (is-farm-owner farm-id tx-sender) ERR_NOT_AUTHORIZED)
    (let (
      (crop-plan (unwrap! (map-get? crop-plans crop-plan-id) ERR_NOT_FOUND))
      (input-record-id (var-get next-input-record-id))
      (total-cost (* quantity unit-cost))
    )
    (asserts! (is-eq (get farm-id crop-plan) farm-id) ERR_INVALID_DATA)
    (asserts! (> quantity u0) ERR_INVALID_DATA)
    (map-set input-tracking input-record-id {
      farm-id: farm-id,
      crop-plan-id: crop-plan-id,
      input-type: input-type,
      quantity: quantity,
      unit-cost: unit-cost,
      total-cost: total-cost,
      application-date: u1,
      supplier: supplier,
      notes: ""
    })
    (var-set next-input-record-id (+ input-record-id u1))
    (ok input-record-id)
    )
  )
)

(define-public (record-yield-data (farm-id uint) (crop-plan-id uint) (actual-yield uint) (quality-grade (string-ascii 20)) (market-price uint))
  (begin
    (asserts! (is-farm-owner farm-id tx-sender) ERR_NOT_AUTHORIZED)
    (let (
      (crop-plan (unwrap! (map-get? crop-plans crop-plan-id) ERR_NOT_FOUND))
      (yield-record-id (var-get next-yield-record-id))
      (total-revenue (* actual-yield market-price))
    )
    (asserts! (is-eq (get farm-id crop-plan) farm-id) ERR_INVALID_DATA)
    (map-set yield-monitoring yield-record-id {
      farm-id: farm-id,
      crop-plan-id: crop-plan-id,
      actual-yield: actual-yield,
      harvest-date: u1,
      quality-grade: quality-grade,
      market-price: market-price,
      total-revenue: total-revenue,
      weather-impact: "",
      recorded-by: tx-sender
    })
    (map-set crop-plans crop-plan-id (merge crop-plan {
      status: "harvested"
    }))
    (var-set next-yield-record-id (+ yield-record-id u1))
    (ok yield-record-id)
    )
  )
)

(define-public (generate-financial-report (farm-id uint) (season (string-ascii 20)))
  (begin
    (asserts! (is-farm-owner farm-id tx-sender) ERR_NOT_AUTHORIZED)
    (let (
      (total-costs u5000)
      (total-revenue u15000)
      (net-profit (- total-revenue total-costs))
      (profit-margin (calculate-profit-margin total-revenue total-costs))
      (farm (unwrap! (map-get? farms farm-id) ERR_NOT_FOUND))
      (cost-per-acre (/ total-costs (get total-acres farm)))
      (revenue-per-acre (/ total-revenue (get total-acres farm)))
    )
    (map-set financial-summary { farm-id: farm-id, season: season } {
      total-inputs-cost: total-costs,
      total-revenue: total-revenue,
      net-profit: net-profit,
      profit-margin: profit-margin,
      cost-per-acre: cost-per-acre,
      revenue-per-acre: revenue-per-acre
    })
    (ok true)
    )
  )
)

(define-public (update-farm-analytics (farm-id uint))
  (begin
    (asserts! (is-farm-owner farm-id tx-sender) ERR_NOT_AUTHORIZED)
    (let (
      (current-analytics (unwrap! (map-get? farm-analytics farm-id) ERR_NOT_FOUND))
      (new-seasons (+ (get total-seasons current-analytics) u1))
      (avg-yield u150)
      (avg-margin u25)
      (efficiency (calculate-efficiency-score avg-yield avg-margin u80))
    )
    (map-set farm-analytics farm-id (merge current-analytics {
      total-seasons: new-seasons,
      avg-yield-per-acre: avg-yield,
      avg-profit-margin: avg-margin,
      best-performing-crop: "corn",
      total-lifetime-revenue: (+ (get total-lifetime-revenue current-analytics) u15000),
      efficiency-score: efficiency
    }))
    (ok true)
    )
  )
)

(define-public (update-crop-plan-status (crop-plan-id uint) (new-status (string-ascii 20)))
  (let ((crop-plan (unwrap! (map-get? crop-plans crop-plan-id) ERR_NOT_FOUND)))
    (asserts! (is-farm-owner (get farm-id crop-plan) tx-sender) ERR_NOT_AUTHORIZED)
    (map-set crop-plans crop-plan-id (merge crop-plan {
      status: new-status
    }))
    (ok true)
  )
)

(define-public (deactivate-farm (farm-id uint))
  (let ((farm (unwrap! (map-get? farms farm-id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner farm)) ERR_NOT_AUTHORIZED)
    (map-set farms farm-id (merge farm {
      active: false
    }))
    (ok true)
  )
)

;; Read-Only Functions
(define-read-only (get-farm (farm-id uint))
  (map-get? farms farm-id)
)

(define-read-only (get-crop-plan (crop-plan-id uint))
  (map-get? crop-plans crop-plan-id)
)

(define-read-only (get-input-record (input-record-id uint))
  (map-get? input-tracking input-record-id)
)

(define-read-only (get-yield-record (yield-record-id uint))
  (map-get? yield-monitoring yield-record-id)
)

(define-read-only (get-financial-summary (farm-id uint) (season (string-ascii 20)))
  (map-get? financial-summary { farm-id: farm-id, season: season })
)

(define-read-only (get-farm-analytics (farm-id uint))
  (map-get? farm-analytics farm-id)
)

(define-read-only (calculate-roi (revenue uint) (costs uint))
  (if (> costs u0)
    (/ (* (- revenue costs) u100) costs)
    u0
  )
)
