;; title: industrial_equipment_rental
;; version: 1.0.0
;; summary: Smart contract for Industrial Equipment Rental

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-RENTAL (err u400))
(define-constant ERR-EQUIPMENT-UNAVAILABLE (err u409))
(define-constant ERR-INSUFFICIENT-DEPOSIT (err u402))
(define-constant ERR-RENTAL-ACTIVE (err u403))
(define-constant ERR-INVALID-DURATION (err u405))

(define-constant MINIMUM-DEPOSIT u100000000)
(define-constant DAILY-RATE u1000000)

(define-data-var next-equipment-id uint u0)
(define-data-var next-rental-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map equipment
  { id: uint }
  {
    name: (string-ascii 64),
    description: (string-ascii 256),
    hourly-rate: uint,
    owner: principal,
    available: bool,
    category: (string-ascii 32),
    created-at: uint
  }
)

(define-map rentals
  { id: uint }
  {
    equipment-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    deposit: uint,
    hourly-rate: uint,
    status: (string-ascii 16),
    damage-fee: uint
  }
)

(define-map equipment-usage
  { equipment-id: uint }
  {
    total-rental-hours: uint,
    total-revenue: uint,
    last-rented-block: uint,
    maintenance-required: bool
  }
)

(define-map renter-history
  { renter: principal }
  {
    total-rentals: uint,
    total-spent: uint,
    rating: uint,
    active-rentals: uint
  }
)

(define-read-only (get-equipment (id uint))
  (map-get? equipment { id: id })
)

(define-read-only (get-rental (id uint))
  (map-get? rentals { id: id })
)

(define-read-only (get-equipment-usage (equipment-id uint))
  (map-get? equipment-usage { equipment-id: equipment-id })
)

(define-read-only (get-renter-history (renter principal))
  (map-get? renter-history { renter: renter })
)

(define-read-only (calculate-rental-cost (equipment-id uint) (duration-hours uint))
  (match (map-get? equipment { id: equipment-id })
    equip-data (ok (* (get hourly-rate equip-data) duration-hours))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-equipment (name (string-ascii 64)) (description (string-ascii 256)) (hourly-rate uint) (category (string-ascii 32)))
  (let
    (
      (equipment-id (var-get next-equipment-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> hourly-rate u0) ERR-INVALID-RENTAL)
    (map-set equipment
      { id: equipment-id }
      {
        name: name,
        description: description,
        hourly-rate: hourly-rate,
        owner: tx-sender,
        available: true,
        category: category,
        created-at: burn-block-height
      }
    )
    (map-set equipment-usage
      { equipment-id: equipment-id }
      {
        total-rental-hours: u0,
        total-revenue: u0,
        last-rented-block: u0,
        maintenance-required: false
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (create-rental (equipment-id uint) (duration-hours uint) (deposit uint))
  (let
    (
      (rental-id (var-get next-rental-id))
      (equipment-data (unwrap! (map-get? equipment { id: equipment-id }) ERR-NOT-FOUND))
      (cost (unwrap! (calculate-rental-cost equipment-id duration-hours) ERR-NOT-FOUND))
    )
    (asserts! (> duration-hours u0) ERR-INVALID-DURATION)
    (asserts! (get available equipment-data) ERR-EQUIPMENT-UNAVAILABLE)
    (asserts! (>= deposit MINIMUM-DEPOSIT) ERR-INSUFFICIENT-DEPOSIT)
    (asserts! (>= deposit cost) ERR-INSUFFICIENT-DEPOSIT)
    (map-set rentals
      { id: rental-id }
      {
        equipment-id: equipment-id,
        renter: tx-sender,
        start-block: burn-block-height,
        end-block: (+ burn-block-height duration-hours),
        deposit: deposit,
        hourly-rate: (get hourly-rate equipment-data),
        status: "active",
        damage-fee: u0
      }
    )
    (map-set equipment
      { id: equipment-id }
      (merge equipment-data { available: false })
    )
    (let
      (
        (current-history (default-to { total-rentals: u0, total-spent: u0, rating: u5, active-rentals: u0 } (map-get? renter-history { renter: tx-sender })))
      )
      (map-set renter-history
        { renter: tx-sender }
        {
          total-rentals: (+ (get total-rentals current-history) u1),
          total-spent: (+ (get total-spent current-history) cost),
          rating: (get rating current-history),
          active-rentals: (+ (get active-rentals current-history) u1)
        }
      )
    )
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

(define-public (return-equipment (rental-id uint) (damage-amount uint))
  (let
    (
      (rental-data (unwrap! (map-get? rentals { id: rental-id }) ERR-NOT-FOUND))
      (equipment-id (get equipment-id rental-data))
      (equipment-data (unwrap! (map-get? equipment { id: equipment-id }) ERR-NOT-FOUND))
      (usage-data (unwrap! (map-get? equipment-usage { equipment-id: equipment-id }) ERR-NOT-FOUND))
      (rental-hours (- (get end-block rental-data) (get start-block rental-data)))
    )
    (asserts! (is-eq (get status rental-data) "active") ERR-RENTAL-ACTIVE)
    (asserts! (is-eq (get renter rental-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (<= damage-amount (get deposit rental-data)) ERR-INVALID-RENTAL)
    (map-set rentals
      { id: rental-id }
      (merge rental-data { status: "completed", damage-fee: damage-amount })
    )
    (map-set equipment
      { id: equipment-id }
      (merge equipment-data { available: true })
    )
    (map-set equipment-usage
      { equipment-id: equipment-id }
      {
        total-rental-hours: (+ (get total-rental-hours usage-data) rental-hours),
        total-revenue: (+ (get total-revenue usage-data) (get deposit rental-data)),
        last-rented-block: burn-block-height,
        maintenance-required: (> damage-amount u0)
      }
    )
    (let
      (
        (current-history (default-to { total-rentals: u0, total-spent: u0, rating: u5, active-rentals: u0 } (map-get? renter-history { renter: tx-sender })))
      )
      (map-set renter-history
        { renter: tx-sender }
        {
          total-rentals: (get total-rentals current-history),
          total-spent: (get total-spent current-history),
          rating: (get rating current-history),
          active-rentals: (if (> (get active-rentals current-history) u0) (- (get active-rentals current-history) u1) u0)
        }
      )
    )
    (ok rental-id)
  )
)
