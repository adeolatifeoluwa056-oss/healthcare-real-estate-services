;; Healthcare Real Estate Property Management Smart Contract
;; Manages medical property planning, lease negotiations, space optimization, and relocation coordination

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PROPERTY_NOT_FOUND (err u101))
(define-constant ERR_LEASE_NOT_FOUND (err u102))
(define-constant ERR_INVALID_TERMS (err u103))
(define-constant ERR_RELOCATION_NOT_FOUND (err u104))

;; Data variables
(define-data-var next-property-id uint u0)
(define-data-var next-lease-id uint u0)
(define-data-var next-relocation-id uint u0)

;; Data maps
(define-map medical-properties
  { property-id: uint }
  {
    property-address: (string-ascii 200),
    property-type: (string-ascii 50),
    total-sqft: uint,
    available-sqft: uint,
    monthly-rate-per-sqft: uint,
    medical-zoning: bool,
    parking-spaces: uint,
    property-owner: principal
  }
)

(define-map lease-agreements
  { lease-id: uint }
  {
    property-id: uint,
    tenant-name: (string-ascii 100),
    lease-term-months: uint,
    monthly-rent: uint,
    security-deposit: uint,
    lease-start-date: uint,
    lease-status: (string-ascii 20),
    property-manager: principal
  }
)

(define-map space-optimization
  { property-id: uint }
  {
    current-utilization: uint,
    optimal-layout: (string-ascii 100),
    renovation-needed: bool,
    estimated-cost: uint,
    efficiency-rating: uint
  }
)

(define-map relocation-projects
  { relocation-id: uint }
  {
    client-name: (string-ascii 100),
    current-property: uint,
    target-property: uint,
    move-date: uint,
    coordination-status: (string-ascii 20),
    relocation-cost: uint,
    coordinator: principal
  }
)

;; Public functions

;; Register medical property
(define-public (register-property (property-address (string-ascii 200)) (property-type (string-ascii 50)) (total-sqft uint) (monthly-rate-per-sqft uint) (parking-spaces uint))
  (let
    (
      (property-id (var-get next-property-id))
    )
    (asserts! (> total-sqft u0) ERR_INVALID_TERMS)
    (asserts! (> monthly-rate-per-sqft u0) ERR_INVALID_TERMS)
    (map-set medical-properties
      { property-id: property-id }
      {
        property-address: property-address,
        property-type: property-type,
        total-sqft: total-sqft,
        available-sqft: total-sqft,
        monthly-rate-per-sqft: monthly-rate-per-sqft,
        medical-zoning: true,
        parking-spaces: parking-spaces,
        property-owner: tx-sender
      }
    )
    (map-set space-optimization
      { property-id: property-id }
      {
        current-utilization: u0,
        optimal-layout: "standard",
        renovation-needed: false,
        estimated-cost: u0,
        efficiency-rating: u80
      }
    )
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

;; Create lease agreement
(define-public (create-lease (property-id uint) (tenant-name (string-ascii 100)) (lease-term-months uint) (monthly-rent uint) (security-deposit uint) (lease-start-date uint))
  (let
    (
      (lease-id (var-get next-lease-id))
      (property (unwrap! (map-get? medical-properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (is-eq (get property-owner property) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> lease-term-months u0) ERR_INVALID_TERMS)
    (asserts! (> monthly-rent u0) ERR_INVALID_TERMS)
    (map-set lease-agreements
      { lease-id: lease-id }
      {
        property-id: property-id,
        tenant-name: tenant-name,
        lease-term-months: lease-term-months,
        monthly-rent: monthly-rent,
        security-deposit: security-deposit,
        lease-start-date: lease-start-date,
        lease-status: "active",
        property-manager: tx-sender
      }
    )
    (var-set next-lease-id (+ lease-id u1))
    (ok lease-id)
  )
)

;; Update space optimization
(define-public (optimize-space (property-id uint) (utilization-pct uint) (optimal-layout (string-ascii 100)) (renovation-needed bool) (estimated-cost uint))
  (let
    (
      (property (unwrap! (map-get? medical-properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (is-eq (get property-owner property) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= utilization-pct u100) ERR_INVALID_TERMS)
    (map-set space-optimization
      { property-id: property-id }
      {
        current-utilization: utilization-pct,
        optimal-layout: optimal-layout,
        renovation-needed: renovation-needed,
        estimated-cost: estimated-cost,
        efficiency-rating: (if (>= utilization-pct u80) u95 u70)
      }
    )
    (ok true)
  )
)

;; Coordinate relocation
(define-public (coordinate-relocation (client-name (string-ascii 100)) (current-property uint) (target-property uint) (move-date uint) (relocation-cost uint))
  (let
    (
      (relocation-id (var-get next-relocation-id))
      (current-prop (unwrap! (map-get? medical-properties { property-id: current-property }) ERR_PROPERTY_NOT_FOUND))
      (target-prop (unwrap! (map-get? medical-properties { property-id: target-property }) ERR_PROPERTY_NOT_FOUND))
    )
    (map-set relocation-projects
      { relocation-id: relocation-id }
      {
        client-name: client-name,
        current-property: current-property,
        target-property: target-property,
        move-date: move-date,
        coordination-status: "planning",
        relocation-cost: relocation-cost,
        coordinator: tx-sender
      }
    )
    (var-set next-relocation-id (+ relocation-id u1))
    (ok relocation-id)
  )
)

;; Update lease status
(define-public (update-lease-status (lease-id uint) (new-status (string-ascii 20)))
  (let
    (
      (lease (unwrap! (map-get? lease-agreements { lease-id: lease-id }) ERR_LEASE_NOT_FOUND))
    )
    (asserts! (is-eq (get property-manager lease) tx-sender) ERR_UNAUTHORIZED)
    (map-set lease-agreements
      { lease-id: lease-id }
      (merge lease { lease-status: new-status })
    )
    (ok true)
  )
)

;; Update relocation status
(define-public (update-relocation-status (relocation-id uint) (new-status (string-ascii 20)))
  (let
    (
      (relocation (unwrap! (map-get? relocation-projects { relocation-id: relocation-id }) ERR_RELOCATION_NOT_FOUND))
    )
    (asserts! (is-eq (get coordinator relocation) tx-sender) ERR_UNAUTHORIZED)
    (map-set relocation-projects
      { relocation-id: relocation-id }
      (merge relocation { coordination-status: new-status })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get property details
(define-read-only (get-property (property-id uint))
  (map-get? medical-properties { property-id: property-id })
)

;; Get lease details
(define-read-only (get-lease (lease-id uint))
  (map-get? lease-agreements { lease-id: lease-id })
)

;; Get space optimization data
(define-read-only (get-space-optimization (property-id uint))
  (map-get? space-optimization { property-id: property-id })
)

;; Get relocation details
(define-read-only (get-relocation (relocation-id uint))
  (map-get? relocation-projects { relocation-id: relocation-id })
)

;; Get total counts
(define-read-only (get-property-count)
  (var-get next-property-id)
)

(define-read-only (get-lease-count)
  (var-get next-lease-id)
)

(define-read-only (get-relocation-count)
  (var-get next-relocation-id)
)

;; Calculate property revenue potential
(define-read-only (calculate-revenue-potential (property-id uint))
  (match (map-get? medical-properties { property-id: property-id })
    property (* (get total-sqft property) (get monthly-rate-per-sqft property))
    u0
  )
)

