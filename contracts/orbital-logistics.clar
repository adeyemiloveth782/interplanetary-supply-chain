;; orbital-logistics
;; Interplanetary Supply Chain - Multi-planet logistics coordination with automated transfers

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-FUEL (err u102))
(define-constant ERR-INVALID-ROUTE (err u103))
(define-constant ERR-CARGO-OVERLOAD (err u104))
(define-constant ERR-ORBIT-UNAVAILABLE (err u105))
(define-constant ERR-TRANSFER-FAILED (err u106))

;; data maps and vars
(define-map cargo-shipments
  { shipment-id: uint }
  {
    sender: principal,
    origin-planet: (string-ascii 20),
    destination-planet: (string-ascii 20),
    cargo-type: (string-ascii 50),
    cargo-weight: uint,
    status: (string-ascii 30),
    departure-time: uint,
    estimated-arrival: uint,
    actual-arrival: (optional uint),
    transport-cost: uint
  }
)

(define-map planetary-resources
  { planet: (string-ascii 20), resource-type: (string-ascii 50) }
  {
    available-quantity: uint,
    reserved-quantity: uint,
    price-per-unit: uint,
    last-updated: uint,
    storage-capacity: uint,
    demand-level: uint
  }
)

(define-map orbital-stations
  { station-id: uint }
  {
    station-name: (string-ascii 50),
    location: (string-ascii 30),
    fuel-capacity: uint,
    current-fuel: uint,
    docking-bays: uint,
    available-bays: uint,
    operational: bool
  }
)

(define-map transport-routes
  { route-id: uint }
  {
    origin: (string-ascii 20),
    destination: (string-ascii 20),
    distance-km: uint,
    travel-time-days: uint,
    fuel-required: uint,
    route-difficulty: uint,
    active: bool
  }
)

(define-map logistics-contracts
  { contract-id: uint }
  {
    contractor: principal,
    contract-type: (string-ascii 30),
    planet-location: (string-ascii 20),
    service-duration: uint,
    payment-amount: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

;; Global counters
(define-data-var next-shipment-id uint u1)
(define-data-var next-station-id uint u1)
(define-data-var next-route-id uint u1)
(define-data-var next-contract-id uint u1)
(define-data-var total-cargo-delivered uint u0)
(define-data-var total-fuel-consumed uint u0)

;; private functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (calculate-transport-cost (weight uint) (distance uint))
  (+ (* weight u1000) (* distance u500)) ;; Base cost calculation
)

(define-private (get-travel-time (origin (string-ascii 20)) (destination (string-ascii 20)))
  (if (is-eq origin "Earth")
    (if (is-eq destination "Mars")
      u180  ;; 6 months to Mars
      (if (is-eq destination "Moon")
        u3   ;; 3 days to Moon
        u30  ;; 30 days to stations
      )
    )
    (if (is-eq origin "Mars")
      (if (is-eq destination "Earth")
        u180
        u90  ;; 3 months Mars to other locations
      )
      u60  ;; 2 months for other routes
    )
  )
)

;; public functions
(define-public (schedule-cargo-shipment
    (origin-planet (string-ascii 20))
    (destination-planet (string-ascii 20))
    (cargo-type (string-ascii 50))
    (cargo-weight uint)
  )
  (let
    (
      (shipment-id (var-get next-shipment-id))
      (travel-time (get-travel-time origin-planet destination-planet))
      (transport-cost (calculate-transport-cost cargo-weight u1000000)) ;; Assume 1M km average
    )
    (asserts! (> cargo-weight u0) ERR-CARGO-OVERLOAD)
    (asserts! (<= cargo-weight u100000) ERR-CARGO-OVERLOAD) ;; Max 100 tons
    
    (map-set cargo-shipments
      { shipment-id: shipment-id }
      {
        sender: tx-sender,
        origin-planet: origin-planet,
        destination-planet: destination-planet,
        cargo-type: cargo-type,
        cargo-weight: cargo-weight,
        status: "scheduled",
        departure-time: block-height,
        estimated-arrival: (+ block-height travel-time),
        actual-arrival: none,
        transport-cost: transport-cost
      }
    )
    
    (var-set next-shipment-id (+ shipment-id u1))
    (ok shipment-id)
  )
)

(define-public (register-orbital-station
    (station-name (string-ascii 50))
    (location (string-ascii 30))
    (fuel-capacity uint)
    (docking-bays uint)
  )
  (let
    (
      (station-id (var-get next-station-id))
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> fuel-capacity u0) ERR-INVALID-ROUTE)
    
    (map-set orbital-stations
      { station-id: station-id }
      {
        station-name: station-name,
        location: location,
        fuel-capacity: fuel-capacity,
        current-fuel: fuel-capacity,
        docking-bays: docking-bays,
        available-bays: docking-bays,
        operational: true
      }
    )
    
    (var-set next-station-id (+ station-id u1))
    (ok station-id)
  )
)

(define-public (update-planetary-inventory
    (planet (string-ascii 20))
    (resource-type (string-ascii 50))
    (quantity uint)
    (price-per-unit uint)
  )
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> quantity u0) ERR-INVALID-ROUTE)
    
    (map-set planetary-resources
      { planet: planet, resource-type: resource-type }
      {
        available-quantity: quantity,
        reserved-quantity: u0,
        price-per-unit: price-per-unit,
        last-updated: block-height,
        storage-capacity: (* quantity u2), ;; 2x current as max capacity
        demand-level: u50 ;; Medium demand by default
      }
    )
    
    (ok true)
  )
)

(define-public (execute-cargo-transfer
    (shipment-id uint)
  )
  (let
    (
      (shipment (unwrap! (map-get? cargo-shipments { shipment-id: shipment-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get sender shipment) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status shipment) "scheduled") ERR-TRANSFER-FAILED)
    
    ;; Update shipment to in-transit
    (map-set cargo-shipments
      { shipment-id: shipment-id }
      (merge shipment { status: "in-transit" })
    )
    
    (ok true)
  )
)

(define-public (complete-delivery
    (shipment-id uint)
  )
  (let
    (
      (shipment (unwrap! (map-get? cargo-shipments { shipment-id: shipment-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED) ;; Only logistics coordinator can complete
    (asserts! (is-eq (get status shipment) "in-transit") ERR-TRANSFER-FAILED)
    
    ;; Update shipment to delivered
    (map-set cargo-shipments
      { shipment-id: shipment-id }
      (merge shipment {
        status: "delivered",
        actual-arrival: (some block-height)
      })
    )
    
    ;; Update global stats
    (var-set total-cargo-delivered (+ (var-get total-cargo-delivered) (get cargo-weight shipment)))
    (var-set total-fuel-consumed (+ (var-get total-fuel-consumed) u10000)) ;; Estimate fuel consumption
    
    (ok true)
  )
)

(define-public (refuel-station
    (station-id uint)
    (fuel-amount uint)
  )
  (let
    (
      (station (unwrap! (map-get? orbital-stations { station-id: station-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (get operational station) ERR-ORBIT-UNAVAILABLE)
    (asserts! (<= (+ (get current-fuel station) fuel-amount) (get fuel-capacity station)) ERR-INSUFFICIENT-FUEL)
    
    (map-set orbital-stations
      { station-id: station-id }
      (merge station {
        current-fuel: (+ (get current-fuel station) fuel-amount)
      })
    )
    
    (ok true)
  )
)

(define-public (create-transport-route
    (origin (string-ascii 20))
    (destination (string-ascii 20))
    (distance-km uint)
    (fuel-required uint)
  )
  (let
    (
      (route-id (var-get next-route-id))
      (travel-time (get-travel-time origin destination))
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> distance-km u0) ERR-INVALID-ROUTE)
    
    (map-set transport-routes
      { route-id: route-id }
      {
        origin: origin,
        destination: destination,
        distance-km: distance-km,
        travel-time-days: travel-time,
        fuel-required: fuel-required,
        route-difficulty: (/ distance-km u1000000), ;; Difficulty based on distance
        active: true
      }
    )
    
    (var-set next-route-id (+ route-id u1))
    (ok route-id)
  )
)

(define-public (reserve-planetary-resource
    (planet (string-ascii 20))
    (resource-type (string-ascii 50))
    (quantity uint)
  )
  (let
    (
      (resource (unwrap! (map-get? planetary-resources { planet: planet, resource-type: resource-type }) ERR-NOT-FOUND))
    )
    (asserts! (>= (get available-quantity resource) quantity) ERR-INSUFFICIENT-FUEL)
    
    (map-set planetary-resources
      { planet: planet, resource-type: resource-type }
      (merge resource {
        available-quantity: (- (get available-quantity resource) quantity),
        reserved-quantity: (+ (get reserved-quantity resource) quantity)
      })
    )
    
    (ok (* quantity (get price-per-unit resource)))
  )
)

;; Read-only functions
(define-read-only (get-shipment-details (shipment-id uint))
  (map-get? cargo-shipments { shipment-id: shipment-id })
)

(define-read-only (get-station-info (station-id uint))
  (map-get? orbital-stations { station-id: station-id })
)

(define-read-only (get-planetary-inventory (planet (string-ascii 20)) (resource-type (string-ascii 50)))
  (map-get? planetary-resources { planet: planet, resource-type: resource-type })
)

(define-read-only (get-route-info (route-id uint))
  (map-get? transport-routes { route-id: route-id })
)

(define-read-only (get-logistics-stats)
  {
    total-shipments: (var-get next-shipment-id),
    total-cargo-delivered: (var-get total-cargo-delivered),
    total-fuel-consumed: (var-get total-fuel-consumed),
    active-stations: (var-get next-station-id),
    active-routes: (var-get next-route-id)
  }
)

(define-read-only (calculate-shipping-cost (weight uint) (distance uint))
  (calculate-transport-cost weight distance)
)
