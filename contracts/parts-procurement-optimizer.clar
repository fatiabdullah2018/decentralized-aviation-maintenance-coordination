;; Parts Procurement Optimizer Contract
;; Optimize aircraft parts procurement and inventory management, track part availability,
;; coordinate supplier relationships, manage lead times, and ensure maintenance efficiency

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u600))
(define-constant err-not-found (err u601))
(define-constant err-unauthorized (err u602))
(define-constant err-insufficient-inventory (err u603))
(define-constant err-invalid-supplier (err u604))
(define-constant err-order-not-approved (err u605))

;; Data Variables
(define-data-var part-id-nonce uint u0)
(define-data-var supplier-id-nonce uint u0)
(define-data-var order-id-nonce uint u0)
(define-data-var inventory-location-nonce uint u0)

;; Part Category Constants
(define-constant category-engine u1)
(define-constant category-avionics u2)
(define-constant category-hydraulics u3)
(define-constant category-electrical u4)
(define-constant category-structural u5)
(define-constant category-consumables u6)

;; Order Status Constants
(define-constant order-draft u1)
(define-constant order-pending u2)
(define-constant order-approved u3)
(define-constant order-shipped u4)
(define-constant order-received u5)
(define-constant order-cancelled u6)

;; Priority Level Constants
(define-constant priority-routine u1)
(define-constant priority-urgent u2)
(define-constant priority-aog u3)        ;; Aircraft on Ground
(define-constant priority-critical u4)

;; Data Maps
(define-map aircraft-parts
  { part-id: uint }
  {
    part-number: (string-ascii 50),
    part-name: (string-ascii 100),
    manufacturer: (string-ascii 50),
    category: uint,
    unit-cost: uint,
    weight: uint,
    dimensions: (string-ascii 50),
    shelf-life: uint,
    certification-required: bool,
    minimum-stock-level: uint,
    lead-time-days: uint,
    interchangeable-parts: (string-ascii 200),
    hazardous: bool
  }
)

(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-ascii 100),
    contact-info: (string-ascii 300),
    certification-level: (string-ascii 50),
    approved-parts: (string-ascii 500),
    geographic-coverage: (string-ascii 200),
    performance-rating: uint,
    on-time-delivery-rate: uint,
    quality-rating: uint,
    payment-terms: (string-ascii 100),
    active: bool,
    total-orders: uint,
    average-lead-time: uint
  }
)

(define-map inventory-locations
  { location-id: uint }
  {
    name: (string-ascii 100),
    address: (string-ascii 200),
    facility-type: (string-ascii 50),
    capacity: uint,
    current-utilization: uint,
    climate-controlled: bool,
    security-level: uint,
    manager: principal,
    operational: bool
  }
)

(define-map parts-inventory
  { location-id: uint, part-id: uint }
  {
    current-stock: uint,
    reserved-stock: uint,
    available-stock: uint,
    reorder-point: uint,
    max-stock-level: uint,
    last-restocked: uint,
    expiry-date: uint,
    condition: (string-ascii 30),
    quarantined: bool,
    lot-number: (string-ascii 30)
  }
)

(define-map procurement-orders
  { order-id: uint }
  {
    part-id: uint,
    supplier-id: uint,
    quantity-ordered: uint,
    unit-price: uint,
    total-cost: uint,
    order-date: uint,
    requested-delivery-date: uint,
    actual-delivery-date: uint,
    priority: uint,
    status: uint,
    aircraft-tail-number: (string-ascii 20),
    maintenance-order-ref: (string-ascii 30),
    approved-by: principal,
    received-by: principal,
    notes: (string-ascii 300)
  }
)

(define-map supplier-contracts
  { supplier-id: uint, part-id: uint }
  {
    contract-price: uint,
    volume-discount: uint,
    lead-time-guaranteed: uint,
    minimum-order-quantity: uint,
    contract-start-date: uint,
    contract-end-date: uint,
    payment-terms: (string-ascii 100),
    warranty-terms: (string-ascii 200),
    active: bool
  }
)

(define-map parts-demand-forecast
  { part-id: uint, period: uint }
  {
    forecasted-demand: uint,
    actual-demand: uint,
    seasonal-factor: uint,
    trend-factor: uint,
    safety-stock-required: uint,
    forecast-accuracy: uint,
    last-updated: uint
  }
)

(define-map supplier-performance
  { supplier-id: uint, period: uint }
  {
    orders-delivered: uint,
    orders-on-time: uint,
    quality-issues: uint,
    cost-savings-achieved: uint,
    lead-time-variance: uint,
    communication-rating: uint,
    overall-score: uint
  }
)

(define-map authorized-procurement-officers
  { officer: principal }
  {
    authorization-level: uint,
    spending-limit: uint,
    authorized-categories: (string-ascii 200),
    active: bool,
    authorization-date: uint
  }
)

(define-map parts-usage-history
  { part-id: uint, aircraft-tail: (string-ascii 20), period: uint }
  {
    quantity-used: uint,
    replacement-reason: (string-ascii 200),
    installation-date: uint,
    expected-service-life: uint,
    actual-service-life: uint,
    failure-mode: (string-ascii 100),
    cost-impact: uint
  }
)

;; Public Functions

;; Register aircraft part
(define-public (register-aircraft-part
  (part-number (string-ascii 50))
  (part-name (string-ascii 100))
  (manufacturer (string-ascii 50))
  (category uint)
  (unit-cost uint)
  (weight uint)
  (dimensions (string-ascii 50))
  (shelf-life uint)
  (certification-required bool)
  (minimum-stock-level uint)
  (lead-time-days uint)
  (interchangeable-parts (string-ascii 200))
  (hazardous bool))
  (let
    ((new-part-id (+ (var-get part-id-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= category category-engine) (<= category category-consumables)) err-invalid-supplier)
    (map-set aircraft-parts
      { part-id: new-part-id }
      {
        part-number: part-number,
        part-name: part-name,
        manufacturer: manufacturer,
        category: category,
        unit-cost: unit-cost,
        weight: weight,
        dimensions: dimensions,
        shelf-life: shelf-life,
        certification-required: certification-required,
        minimum-stock-level: minimum-stock-level,
        lead-time-days: lead-time-days,
        interchangeable-parts: interchangeable-parts,
        hazardous: hazardous
      }
    )
    (var-set part-id-nonce new-part-id)
    (ok new-part-id)
  )
)

;; Register supplier
(define-public (register-supplier
  (name (string-ascii 100))
  (contact-info (string-ascii 300))
  (certification-level (string-ascii 50))
  (approved-parts (string-ascii 500))
  (geographic-coverage (string-ascii 200))
  (performance-rating uint)
  (payment-terms (string-ascii 100)))
  (let
    ((new-supplier-id (+ (var-get supplier-id-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set suppliers
      { supplier-id: new-supplier-id }
      {
        name: name,
        contact-info: contact-info,
        certification-level: certification-level,
        approved-parts: approved-parts,
        geographic-coverage: geographic-coverage,
        performance-rating: performance-rating,
        on-time-delivery-rate: u100,
        quality-rating: u100,
        payment-terms: payment-terms,
        active: true,
        total-orders: u0,
        average-lead-time: u0
      }
    )
    (var-set supplier-id-nonce new-supplier-id)
    (ok new-supplier-id)
  )
)

;; Register inventory location
(define-public (register-inventory-location
  (name (string-ascii 100))
  (address (string-ascii 200))
  (facility-type (string-ascii 50))
  (capacity uint)
  (climate-controlled bool)
  (security-level uint)
  (manager principal))
  (let
    ((new-location-id (+ (var-get inventory-location-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set inventory-locations
      { location-id: new-location-id }
      {
        name: name,
        address: address,
        facility-type: facility-type,
        capacity: capacity,
        current-utilization: u0,
        climate-controlled: climate-controlled,
        security-level: security-level,
        manager: manager,
        operational: true
      }
    )
    (var-set inventory-location-nonce new-location-id)
    (ok new-location-id)
  )
)

;; Update parts inventory
(define-public (update-parts-inventory
  (location-id uint)
  (part-id uint)
  (current-stock uint)
  (reserved-stock uint)
  (reorder-point uint)
  (max-stock-level uint)
  (expiry-date uint)
  (condition (string-ascii 30))
  (lot-number (string-ascii 30)))
  (let
    ((location-data (unwrap! (map-get? inventory-locations { location-id: location-id }) err-not-found))
     (available-stock (- current-stock reserved-stock)))
    (asserts! (is-authorized-procurement-officer tx-sender) err-unauthorized)
    (map-set parts-inventory
      { location-id: location-id, part-id: part-id }
      {
        current-stock: current-stock,
        reserved-stock: reserved-stock,
        available-stock: available-stock,
        reorder-point: reorder-point,
        max-stock-level: max-stock-level,
        last-restocked: stacks-block-height,
        expiry-date: expiry-date,
        condition: condition,
        quarantined: false,
        lot-number: lot-number
      }
    )
    (ok true)
  )
)

;; Create procurement order
(define-public (create-procurement-order
  (part-id uint)
  (supplier-id uint)
  (quantity-ordered uint)
  (unit-price uint)
  (requested-delivery-date uint)
  (priority uint)
  (aircraft-tail-number (string-ascii 20))
  (maintenance-order-ref (string-ascii 30))
  (notes (string-ascii 300)))
  (let
    ((new-order-id (+ (var-get order-id-nonce) u1))
     (total-cost (* quantity-ordered unit-price))
     (part-data (unwrap! (map-get? aircraft-parts { part-id: part-id }) err-not-found))
     (supplier-data (unwrap! (map-get? suppliers { supplier-id: supplier-id }) err-not-found)))
    (asserts! (is-authorized-procurement-officer tx-sender) err-unauthorized)
    (asserts! (get active supplier-data) err-invalid-supplier)
    (asserts! (and (>= priority priority-routine) (<= priority priority-critical)) err-invalid-supplier)
    (map-set procurement-orders
      { order-id: new-order-id }
      {
        part-id: part-id,
        supplier-id: supplier-id,
        quantity-ordered: quantity-ordered,
        unit-price: unit-price,
        total-cost: total-cost,
        order-date: stacks-block-height,
        requested-delivery-date: requested-delivery-date,
        actual-delivery-date: u0,
        priority: priority,
        status: order-pending,
        aircraft-tail-number: aircraft-tail-number,
        maintenance-order-ref: maintenance-order-ref,
        approved-by: tx-sender,
        received-by: tx-sender,
        notes: notes
      }
    )
    (var-set order-id-nonce new-order-id)
    (ok new-order-id)
  )
)

;; Update order status
(define-public (update-order-status
  (order-id uint)
  (new-status uint)
  (actual-delivery-date uint))
  (let
    ((order-data (unwrap! (map-get? procurement-orders { order-id: order-id }) err-not-found)))
    (asserts! (is-authorized-procurement-officer tx-sender) err-unauthorized)
    (map-set procurement-orders
      { order-id: order-id }
      (merge order-data {
        status: new-status,
        actual-delivery-date: actual-delivery-date,
        received-by: (if (is-eq new-status order-received) tx-sender (get received-by order-data))
      })
    )
    (if (is-eq new-status order-received)
        (begin (update-inventory-on-receipt order-id) (ok true))
        (ok true)
    )
  )
)

;; Set supplier contract terms
(define-public (set-supplier-contract
  (supplier-id uint)
  (part-id uint)
  (contract-price uint)
  (volume-discount uint)
  (lead-time-guaranteed uint)
  (minimum-order-quantity uint)
  (contract-end-date uint)
  (payment-terms (string-ascii 100))
  (warranty-terms (string-ascii 200)))
  (let
    ((supplier-data (unwrap! (map-get? suppliers { supplier-id: supplier-id }) err-not-found))
     (part-data (unwrap! (map-get? aircraft-parts { part-id: part-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set supplier-contracts
      { supplier-id: supplier-id, part-id: part-id }
      {
        contract-price: contract-price,
        volume-discount: volume-discount,
        lead-time-guaranteed: lead-time-guaranteed,
        minimum-order-quantity: minimum-order-quantity,
        contract-start-date: stacks-block-height,
        contract-end-date: contract-end-date,
        payment-terms: payment-terms,
        warranty-terms: warranty-terms,
        active: true
      }
    )
    (ok true)
  )
)

;; Record parts usage
(define-public (record-parts-usage
  (part-id uint)
  (aircraft-tail (string-ascii 20))
  (period uint)
  (quantity-used uint)
  (replacement-reason (string-ascii 200))
  (expected-service-life uint)
  (actual-service-life uint)
  (failure-mode (string-ascii 100))
  (cost-impact uint))
  (let
    ((part-data (unwrap! (map-get? aircraft-parts { part-id: part-id }) err-not-found)))
    (asserts! (is-authorized-procurement-officer tx-sender) err-unauthorized)
    (map-set parts-usage-history
      { part-id: part-id, aircraft-tail: aircraft-tail, period: period }
      {
        quantity-used: quantity-used,
        replacement-reason: replacement-reason,
        installation-date: stacks-block-height,
        expected-service-life: expected-service-life,
        actual-service-life: actual-service-life,
        failure-mode: failure-mode,
        cost-impact: cost-impact
      }
    )
    (ok true)
  )
)

;; Update demand forecast
(define-public (update-demand-forecast
  (part-id uint)
  (period uint)
  (forecasted-demand uint)
  (seasonal-factor uint)
  (trend-factor uint)
  (safety-stock-required uint))
  (let
    ((part-data (unwrap! (map-get? aircraft-parts { part-id: part-id }) err-not-found)))
    (asserts! (is-authorized-procurement-officer tx-sender) err-unauthorized)
    (map-set parts-demand-forecast
      { part-id: part-id, period: period }
      {
        forecasted-demand: forecasted-demand,
        actual-demand: u0,
        seasonal-factor: seasonal-factor,
        trend-factor: trend-factor,
        safety-stock-required: safety-stock-required,
        forecast-accuracy: u0,
        last-updated: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Authorize procurement officer
(define-public (authorize-procurement-officer
  (officer principal)
  (authorization-level uint)
  (spending-limit uint)
  (authorized-categories (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-procurement-officers
      { officer: officer }
      {
        authorization-level: authorization-level,
        spending-limit: spending-limit,
        authorized-categories: authorized-categories,
        active: true,
        authorization-date: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get part details
(define-read-only (get-part-details (part-id uint))
  (map-get? aircraft-parts { part-id: part-id })
)

;; Get supplier details
(define-read-only (get-supplier-details (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

;; Get inventory status
(define-read-only (get-inventory-status (location-id uint) (part-id uint))
  (map-get? parts-inventory { location-id: location-id, part-id: part-id })
)

;; Get procurement order
(define-read-only (get-procurement-order (order-id uint))
  (map-get? procurement-orders { order-id: order-id })
)

;; Get supplier contract
(define-read-only (get-supplier-contract (supplier-id uint) (part-id uint))
  (map-get? supplier-contracts { supplier-id: supplier-id, part-id: part-id })
)

;; Get demand forecast
(define-read-only (get-demand-forecast (part-id uint) (period uint))
  (map-get? parts-demand-forecast { part-id: part-id, period: period })
)

;; Check if procurement officer is authorized
(define-read-only (is-authorized-procurement-officer (officer principal))
  (default-to false (get active (map-get? authorized-procurement-officers { officer: officer })))
)

;; Get parts usage history
(define-read-only (get-parts-usage-history (part-id uint) (aircraft-tail (string-ascii 20)) (period uint))
  (map-get? parts-usage-history { part-id: part-id, aircraft-tail: aircraft-tail, period: period })
)

;; Check inventory levels for reorder
(define-read-only (check-reorder-needed (location-id uint) (part-id uint))
  (match (map-get? parts-inventory { location-id: location-id, part-id: part-id })
    inventory-data
    (<= (get available-stock inventory-data) (get reorder-point inventory-data))
    false
  )
)

;; Get optimal supplier for part
(define-read-only (get-optimal-supplier (part-id uint))
  ;; Simplified logic - in real implementation would analyze multiple factors
  (match (map-get? aircraft-parts { part-id: part-id })
    part-data
    u1  ;; Return supplier ID 1 as default
    u0
  )
)

;; Calculate total inventory value
(define-read-only (calculate-inventory-value (location-id uint))
  ;; Simplified calculation - would need iteration in full implementation
  (ok u0)
)

;; Private Functions

;; Update inventory on order receipt
(define-private (update-inventory-on-receipt (order-id uint))
  (match (map-get? procurement-orders { order-id: order-id })
    order-data
    (let
      ((part-id (get part-id order-data))
       (quantity (get quantity-ordered order-data)))
      ;; In full implementation, would update inventory levels
      true
    )
    false
  )
)

