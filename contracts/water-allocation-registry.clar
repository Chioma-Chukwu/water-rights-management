;; title: water-allocation-registry
;; version: 1.0.0
;; summary: Water rights management with trading, conservation, and drought protocols
;; description: Tracks ownership, usage monitoring, trading markets, conservation incentives,
;;              and emergency drought response with IoT integration

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-RIGHT-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-ALLOCATION (err u102))
(define-constant ERR-USAGE-EXCEEDED (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-DROUGHT-ACTIVE (err u105))
(define-constant ERR-LISTING-NOT-FOUND (err u106))

;; Drought levels
(define-constant LEVEL-NORMAL u0)
(define-constant LEVEL-WATCH u1)
(define-constant LEVEL-WARNING u2)
(define-constant LEVEL-EMERGENCY u3)

;; data vars
(define-data-var right-counter uint u0)
(define-data-var listing-counter uint u0)
(define-data-var drought-level uint LEVEL-NORMAL)
(define-data-var total-allocation uint u0)
(define-data-var total-usage uint u0)

;; data maps
(define-map water-rights
  { right-id: uint }
  {
    owner: principal,
    allocation: uint,
    usage-current-period: uint,
    location: (string-utf8 100),
    source-type: (string-utf8 50),
    created-at: uint,
    last-updated: uint
  }
)

(define-map usage-history
  { right-id: uint, period: uint }
  { usage: uint, reported-at: uint }
)

(define-map market-listings
  { listing-id: uint }
  {
    right-id: uint,
    seller: principal,
    amount: uint,
    price-per-unit: uint,
    active: bool,
    created-at: uint
  }
)

(define-map conservation-rewards
  { owner: principal }
  { total-saved: uint, rewards-earned: uint }
)

(define-map drought-restrictions
  { level: uint }
  { max-usage-percent: uint }
)

(define-map iot-devices
  { device-id: (buff 32) }
  { right-id: uint, owner: principal, active: bool }
)

;; private functions
(define-private (is-right-owner (right-id uint) (caller principal))
  (let ((right (unwrap! (map-get? water-rights { right-id: right-id }) false)))
    (is-eq caller (get owner right))
  )
)

;; public functions
(define-public (register-water-right
  (allocation uint)
  (location (string-utf8 100))
  (source-type (string-utf8 50))
)
  (let ((right-id (+ (var-get right-counter) u1)))
    (asserts! (> allocation u0) ERR-INVALID-AMOUNT)
    
    (map-set water-rights
      { right-id: right-id }
      {
        owner: tx-sender,
        allocation: allocation,
        usage-current-period: u0,
        location: location,
        source-type: source-type,
        created-at: stacks-block-height,
        last-updated: stacks-block-height
      }
    )
    
    (var-set right-counter right-id)
    (var-set total-allocation (+ (var-get total-allocation) allocation))
    (ok right-id)
  )
)

(define-public (report-usage (right-id uint) (usage uint))
  (let ((right (unwrap! (map-get? water-rights { right-id: right-id }) ERR-RIGHT-NOT-FOUND)))
    (asserts! (is-right-owner right-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= (+ (get usage-current-period right) usage) (get allocation right)) ERR-USAGE-EXCEEDED)
    
    (map-set water-rights
      { right-id: right-id }
      (merge right {
        usage-current-period: (+ (get usage-current-period right) usage),
        last-updated: stacks-block-height
      })
    )
    
    (map-set usage-history
      { right-id: right-id, period: stacks-block-height }
      { usage: usage, reported-at: stacks-block-height }
    )
    
    (var-set total-usage (+ (var-get total-usage) usage))
    (ok true)
  )
)

(define-public (transfer-water-right (right-id uint) (new-owner principal))
  (let ((right (unwrap! (map-get? water-rights { right-id: right-id }) ERR-RIGHT-NOT-FOUND)))
    (asserts! (is-right-owner right-id tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set water-rights
      { right-id: right-id }
      (merge right { owner: new-owner, last-updated: stacks-block-height })
    )
    
    (ok true)
  )
)

(define-public (list-for-sale (right-id uint) (amount uint) (price-per-unit uint))
  (let (
    (right (unwrap! (map-get? water-rights { right-id: right-id }) ERR-RIGHT-NOT-FOUND))
    (listing-id (+ (var-get listing-counter) u1))
  )
    (asserts! (is-right-owner right-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount (get allocation right)) ERR-INSUFFICIENT-ALLOCATION)
    (asserts! (> price-per-unit u0) ERR-INVALID-AMOUNT)
    
    (map-set market-listings
      { listing-id: listing-id }
      {
        right-id: right-id,
        seller: tx-sender,
        amount: amount,
        price-per-unit: price-per-unit,
        active: true,
        created-at: stacks-block-height
      }
    )
    
    (var-set listing-counter listing-id)
    (ok listing-id)
  )
)

(define-public (purchase-water-rights (listing-id uint))
  (let (
    (listing (unwrap! (map-get? market-listings { listing-id: listing-id }) ERR-LISTING-NOT-FOUND))
    (right (unwrap! (map-get? water-rights { right-id: (get right-id listing) }) ERR-RIGHT-NOT-FOUND))
  )
    (asserts! (get active listing) ERR-LISTING-NOT-FOUND)
    (asserts! (not (is-eq tx-sender (get seller listing))) ERR-NOT-AUTHORIZED)
    
    ;; In production, transfer payment here
    
    (map-set water-rights
      { right-id: (get right-id listing) }
      (merge right {
        allocation: (- (get allocation right) (get amount listing)),
        last-updated: stacks-block-height
      })
    )
    
    ;; Create new right for buyer
    (let ((new-right-id (+ (var-get right-counter) u1)))
      (map-set water-rights
        { right-id: new-right-id }
        {
          owner: tx-sender,
          allocation: (get amount listing),
          usage-current-period: u0,
          location: (get location right),
          source-type: (get source-type right),
          created-at: stacks-block-height,
          last-updated: stacks-block-height
        }
      )
      (var-set right-counter new-right-id)
    )
    
    (map-set market-listings
      { listing-id: listing-id }
      (merge listing { active: false })
    )
    
    (ok true)
  )
)

(define-public (award-conservation-reward (right-id uint) (saved-amount uint))
  (let (
    (right (unwrap! (map-get? water-rights { right-id: right-id }) ERR-RIGHT-NOT-FOUND))
    (rewards (default-to { total-saved: u0, rewards-earned: u0 } (map-get? conservation-rewards { owner: (get owner right) })))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set conservation-rewards
      { owner: (get owner right) }
      {
        total-saved: (+ (get total-saved rewards) saved-amount),
        rewards-earned: (+ (get rewards-earned rewards) (/ saved-amount u10))
      }
    )
    
    (ok true)
  )
)

(define-public (declare-drought (level uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= level LEVEL-EMERGENCY) ERR-INVALID-AMOUNT)
    
    (var-set drought-level level)
    (ok true)
  )
)

(define-public (register-iot-device (device-id (buff 32)) (right-id uint))
  (let ((right (unwrap! (map-get? water-rights { right-id: right-id }) ERR-RIGHT-NOT-FOUND)))
    (asserts! (is-right-owner right-id tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set iot-devices
      { device-id: device-id }
      { right-id: right-id, owner: tx-sender, active: true }
    )
    
    (ok true)
  )
)

(define-public (reset-usage-period (right-id uint))
  (let ((right (unwrap! (map-get? water-rights { right-id: right-id }) ERR-RIGHT-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set water-rights
      { right-id: right-id }
      (merge right { usage-current-period: u0, last-updated: stacks-block-height })
    )
    
    (ok true)
  )
)

;; read only functions
(define-read-only (get-water-right (right-id uint))
  (ok (map-get? water-rights { right-id: right-id }))
)

(define-read-only (get-usage-history (right-id uint) (period uint))
  (ok (map-get? usage-history { right-id: right-id, period: period }))
)

(define-read-only (get-market-listing (listing-id uint))
  (ok (map-get? market-listings { listing-id: listing-id }))
)

(define-read-only (get-conservation-rewards (owner principal))
  (ok (map-get? conservation-rewards { owner: owner }))
)

(define-read-only (get-drought-level)
  (ok (var-get drought-level))
)

(define-read-only (get-total-allocation)
  (ok (var-get total-allocation))
)

(define-read-only (get-total-usage)
  (ok (var-get total-usage))
)

(define-read-only (get-right-count)
  (ok (var-get right-counter))
)
