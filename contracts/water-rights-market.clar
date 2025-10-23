;; water-rights-market
;; Tracks water rights ownership, facilitates trading, verifies delivery through IoT sensors, and settles payments

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-insufficient-rights (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-order-inactive (err u105))
(define-constant err-already-verified (err u106))
(define-constant err-delivery-failed (err u107))

;; Order status
(define-constant status-open u1)
(define-constant status-filled u2)
(define-constant status-verifying u3)
(define-constant status-completed u4)
(define-constant status-cancelled u5)

;; Data Variables
(define-data-var rights-nonce uint u0)
(define-data-var order-nonce uint u0)
(define-data-var total-volume-traded uint u0)

;; Data Maps

;; Water rights ownership
(define-map water-rights
  uint
  {
    owner: principal,
    volume-cubic-meters: uint,
    location: (string-ascii 100),
    annual-allocation: uint,
    used-volume: uint,
    created-at: uint
  }
)

;; Maps owner to their rights IDs
(define-map owner-rights
  principal
  (list 50 uint)
)

;; Trading orders
(define-map trade-orders
  uint
  {
    seller: principal,
    rights-id: uint,
    volume: uint,
    price-per-unit: uint,
    status: uint,
    created-at: uint,
    buyer: (optional principal),
    filled-at: (optional uint)
  }
)

;; Delivery verification records
(define-map delivery-verifications
  uint ;; order-id
  {
    verified-volume: uint,
    verifier: principal,
    verified-at: uint,
    sensor-data-hash: (buff 32)
  }
)

;; Usage tracking
(define-map usage-records
  { rights-id: uint, period: uint }
  {
    volume-used: uint,
    recorded-at: uint
  }
)

;; Authorized verifiers (IoT sensors/oracles)
(define-map authorized-verifiers
  principal
  {
    name: (string-ascii 100),
    active: bool
  }
)

;; Public Functions

;; Register water rights
(define-public (register-water-rights
  (volume-cubic-meters uint)
  (location (string-ascii 100))
  (annual-allocation uint)
)
  (let
    (
      (rights-id (var-get rights-nonce))
      (owner-rights-list (default-to (list) (map-get? owner-rights tx-sender)))
    )
    (asserts! (> volume-cubic-meters u0) err-invalid-amount)
    
    (map-set water-rights rights-id {
      owner: tx-sender,
      volume-cubic-meters: volume-cubic-meters,
      location: location,
      annual-allocation: annual-allocation,
      used-volume: u0,
      created-at: block-height
    })
    
    (map-set owner-rights tx-sender
      (unwrap! (as-max-len? (append owner-rights-list rights-id) u50) err-invalid-amount)
    )
    
    (var-set rights-nonce (+ rights-id u1))
    (ok rights-id)
  )
)

;; Create sell order
(define-public (create-sell-order
  (rights-id uint)
  (volume uint)
  (price-per-unit uint)
)
  (let
    (
      (rights (unwrap! (map-get? water-rights rights-id) err-not-found))
      (order-id (var-get order-nonce))
    )
    (asserts! (is-eq tx-sender (get owner rights)) err-not-authorized)
    (asserts! (<= volume (- (get volume-cubic-meters rights) (get used-volume rights))) err-insufficient-rights)
    (asserts! (> volume u0) err-invalid-amount)
    (asserts! (> price-per-unit u0) err-invalid-amount)
    
    (map-set trade-orders order-id {
      seller: tx-sender,
      rights-id: rights-id,
      volume: volume,
      price-per-unit: price-per-unit,
      status: status-open,
      created-at: block-height,
      buyer: none,
      filled-at: none
    })
    
    (var-set order-nonce (+ order-id u1))
    (ok order-id)
  )
)

;; Fill buy order
(define-public (fill-order (order-id uint))
  (let
    (
      (order (unwrap! (map-get? trade-orders order-id) err-not-found))
      (total-price (* (get volume order) (get price-per-unit order)))
    )
    (asserts! (is-eq (get status order) status-open) err-order-inactive)
    
    ;; Transfer payment to contract (escrow)
    (try! (stx-transfer? total-price tx-sender (as-contract tx-sender)))
    
    (map-set trade-orders order-id
      (merge order {
        status: status-verifying,
        buyer: (some tx-sender),
        filled-at: (some block-height)
      })
    )
    (ok true)
  )
)

;; Verify delivery (called by authorized verifier/IoT sensor)
(define-public (verify-delivery
  (order-id uint)
  (verified-volume uint)
  (sensor-data-hash (buff 32))
)
  (let
    (
      (order (unwrap! (map-get? trade-orders order-id) err-not-found))
      (verifier-data (unwrap! (map-get? authorized-verifiers tx-sender) err-not-authorized))
      (rights (unwrap! (map-get? water-rights (get rights-id order)) err-not-found))
      (total-price (* (get volume order) (get price-per-unit order)))
    )
    (asserts! (get active verifier-data) err-not-authorized)
    (asserts! (is-eq (get status order) status-verifying) err-order-inactive)
    (asserts! (>= verified-volume (/ (* (get volume order) u95) u100)) err-delivery-failed) ;; 95% threshold
    
    ;; Record verification
    (map-set delivery-verifications order-id {
      verified-volume: verified-volume,
      verifier: tx-sender,
      verified-at: block-height,
      sensor-data-hash: sensor-data-hash
    })
    
    ;; Transfer payment to seller
    (try! (as-contract (stx-transfer? total-price tx-sender (get seller order))))
    
    ;; Update water rights
    (map-set water-rights (get rights-id order)
      (merge rights {
        used-volume: (+ (get used-volume rights) (get volume order)),
        owner: (unwrap-panic (get buyer order))
      })
    )
    
    ;; Complete order
    (map-set trade-orders order-id
      (merge order { status: status-completed })
    )
    
    (var-set total-volume-traded (+ (var-get total-volume-traded) verified-volume))
    (ok true)
  )
)

;; Record usage
(define-public (record-usage (rights-id uint) (period uint) (volume-used uint))
  (let
    ((rights (unwrap! (map-get? water-rights rights-id) err-not-found)))
    (asserts! (is-eq tx-sender (get owner rights)) err-not-authorized)
    
    (map-set usage-records { rights-id: rights-id, period: period } {
      volume-used: volume-used,
      recorded-at: block-height
    })
    
    (map-set water-rights rights-id
      (merge rights { used-volume: (+ (get used-volume rights) volume-used) })
    )
    (ok true)
  )
)

;; Cancel order
(define-public (cancel-order (order-id uint))
  (let
    ((order (unwrap! (map-get? trade-orders order-id) err-not-found)))
    (asserts! (is-eq tx-sender (get seller order)) err-not-authorized)
    (asserts! (is-eq (get status order) status-open) err-order-inactive)
    
    (map-set trade-orders order-id
      (merge order { status: status-cancelled })
    )
    (ok true)
  )
)

;; Authorize verifier (owner only)
(define-public (authorize-verifier (verifier principal) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-verifiers verifier {
      name: name,
      active: true
    })
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-water-rights (rights-id uint))
  (ok (unwrap! (map-get? water-rights rights-id) err-not-found))
)

(define-read-only (get-trade-order (order-id uint))
  (ok (unwrap! (map-get? trade-orders order-id) err-not-found))
)

(define-read-only (get-owner-rights (owner principal))
  (ok (default-to (list) (map-get? owner-rights owner)))
)

(define-read-only (get-delivery-verification (order-id uint))
  (ok (map-get? delivery-verifications order-id))
)

(define-read-only (get-usage-record (rights-id uint) (period uint))
  (ok (map-get? usage-records { rights-id: rights-id, period: period }))
)

(define-read-only (is-authorized-verifier (verifier principal))
  (match (map-get? authorized-verifiers verifier)
    data (ok (get active data))
    (ok false)
  )
)

(define-read-only (get-platform-stats)
  (ok {
    total-rights: (var-get rights-nonce),
    total-orders: (var-get order-nonce),
    total-volume-traded: (var-get total-volume-traded)
  })
)
