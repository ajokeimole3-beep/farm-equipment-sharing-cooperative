;; title: farm_equipment_sharing_cooperative
;; version: 1.0.0
;; summary: Smart contract for Farm Equipment Sharing Cooperative

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INVALID-DURATION u400)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-equipment-id uint u0)
(define-data-var next-booking-id uint u0)

(define-map equipment
  { equipment-id: uint }
  { 
    name: (string-ascii 64),
    owner: principal,
    location: (string-ascii 128),
    hourly-rate: uint,
    available: bool,
    created-block: uint
  }
)

(define-map bookings
  { booking-id: uint }
  {
    equipment-id: uint,
    renter: principal,
    start-block: uint,
    duration-blocks: uint,
    total-cost: uint,
    completed: bool
  }
)

(define-map member-balance
  { member: principal }
  { balance: uint }
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-member-balance (member principal))
  (default-to u0 (get balance (map-get? member-balance { member: member })))
)

(define-public (register-equipment (name (string-ascii 64)) (location (string-ascii 128)) (hourly-rate uint))
  (let
    (
      (equipment-id (var-get next-equipment-id))
    )
    (map-set equipment
      { equipment-id: equipment-id }
      {
        name: name,
        owner: tx-sender,
        location: location,
        hourly-rate: hourly-rate,
        available: true,
        created-block: burn-block-height
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (book-equipment (equipment-id uint) (duration-blocks uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) (err ERR-NOT-FOUND)))
      (hourly-rate (get hourly-rate equipment-data))
      (total-cost (* hourly-rate duration-blocks))
      (booking-id (var-get next-booking-id))
      (member-bal (get-member-balance tx-sender))
    )
    (asserts! (get available equipment-data) (err ERR-ALREADY-BOOKED))
    (asserts! (> duration-blocks u0) (err ERR-INVALID-DURATION))
    (asserts! (>= member-bal total-cost) (err ERR-INSUFFICIENT-BALANCE))
    (map-set bookings
      { booking-id: booking-id }
      {
        equipment-id: equipment-id,
        renter: tx-sender,
        start-block: burn-block-height,
        duration-blocks: duration-blocks,
        total-cost: total-cost,
        completed: false
      }
    )
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { available: false })
    )
    (map-set member-balance
      { member: tx-sender }
      { balance: (- member-bal total-cost) }
    )
    (map-set member-balance
      { member: (get owner equipment-data) }
      { balance: (+ (get-member-balance (get owner equipment-data)) total-cost) }
    )
    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)
  )
)

(define-public (return-equipment (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? bookings { booking-id: booking-id }) (err ERR-NOT-FOUND)))
      (equipment-id (get equipment-id booking))
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) (err ERR-NOT-FOUND)))
    )
    (asserts! (is-eq (get renter booking) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (not (get completed booking)) (err ERR-ALREADY-BOOKED))
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { completed: true })
    )
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { available: true })
    )
    (ok true)
  )
)

(define-public (deposit-funds (amount uint))
  (let
    (
      (current-balance (get-member-balance tx-sender))
    )
    (map-set member-balance
      { member: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)
