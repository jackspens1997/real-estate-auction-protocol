;; Bid Engine Contract
;; Handles bidding logic and determines the winning bidder fairly in real estate auctions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u200))
(define-constant err-invalid-bid (err u201))
(define-constant err-bid-too-low (err u202))
(define-constant err-auction-not-active (err u203))
(define-constant err-auction-ended (err u204))
(define-constant err-property-not-found (err u205))
(define-constant err-self-bid (err u206))
(define-constant err-insufficient-funds (err u207))
(define-constant err-bid-not-found (err u208))
(define-constant err-already-withdrawn (err u209))
(define-constant err-cannot-withdraw-winning (err u210))

;; Minimum bid increment (in basis points, e.g., 500 = 5%)
(define-constant min-bid-increment u500)

;; Data Variables
(define-data-var total-bids uint u0)

;; Bid structure
(define-map bids
  { bid-id: uint }
  {
    property-id: uint,
    bidder: principal,
    amount: uint,
    timestamp: uint,
    withdrawn: bool
  }
)

;; Track highest bid per property
(define-map property-highest-bid
  { property-id: uint }
  {
    bid-id: uint,
    amount: uint,
    bidder: principal
  }
)

;; Track bid count per property
(define-map property-bid-count
  { property-id: uint }
  { count: uint }
)

;; Track bidder's bids on properties
(define-map bidder-property-bids
  { bidder: principal, property-id: uint, index: uint }
  { bid-id: uint }
)

(define-map bidder-property-bid-count
  { bidder: principal, property-id: uint }
  { count: uint }
)

;; Track total bid amount by bidder on property (for refund purposes)
(define-map bidder-property-total
  { bidder: principal, property-id: uint }
  { total: uint }
)

;; Winner tracking
(define-map auction-winners
  { property-id: uint }
  {
    winner: principal,
    winning-bid: uint,
    finalized-at: uint
  }
)

;; Read-only functions

(define-read-only (get-bid (bid-id uint))
  (map-get? bids { bid-id: bid-id })
)

(define-read-only (get-highest-bid (property-id uint))
  (map-get? property-highest-bid { property-id: property-id })
)

(define-read-only (get-property-bid-count (property-id uint))
  (default-to { count: u0 } (map-get? property-bid-count { property-id: property-id }))
)

(define-read-only (get-bidder-property-bid-count (bidder principal) (property-id uint))
  (default-to { count: u0 } (map-get? bidder-property-bid-count { bidder: bidder, property-id: property-id }))
)

(define-read-only (get-auction-winner (property-id uint))
  (map-get? auction-winners { property-id: property-id })
)

(define-read-only (get-total-bids)
  (ok (var-get total-bids))
)

(define-read-only (calculate-min-bid (property-id uint) (starting-price uint))
  (match (map-get? property-highest-bid { property-id: property-id })
    highest-bid
      (let
        ((current-amount (get amount highest-bid))
         (increment (/ (* current-amount min-bid-increment) u10000)))
        (ok (+ current-amount increment))
      )
    (ok starting-price)
  )
)

(define-read-only (is-winning-bidder (property-id uint) (bidder principal))
  (match (map-get? property-highest-bid { property-id: property-id })
    highest-bid
      (is-eq (get bidder highest-bid) bidder)
    false
  )
)

;; Public functions

(define-public (place-bid (property-id uint) (amount uint))
  (let
    (
      (bid-id (+ (var-get total-bids) u1))
      (bidder tx-sender)
      (current-time stacks-block-height)
      (current-highest (map-get? property-highest-bid { property-id: property-id }))
      (bid-count (default-to { count: u0 } (map-get? property-bid-count { property-id: property-id })))
      (bidder-count (default-to { count: u0 } (map-get? bidder-property-bid-count { bidder: bidder, property-id: property-id })))
      (bidder-total (default-to { total: u0 } (map-get? bidder-property-total { bidder: bidder, property-id: property-id })))
    )
    ;; Validate bid amount is positive
    (asserts! (> amount u0) err-invalid-bid)

    ;; Check if bid meets minimum requirements
    (match current-highest
      highest
        (let
          ((min-required (+ (get amount highest) (/ (* (get amount highest) min-bid-increment) u10000))))
          (asserts! (>= amount min-required) err-bid-too-low)
        )
      ;; No previous bid, accept any positive amount
      true
    )

    ;; Store bid
    (map-set bids
      { bid-id: bid-id }
      {
        property-id: property-id,
        bidder: bidder,
        amount: amount,
        timestamp: current-time,
        withdrawn: false
      }
    )

    ;; Update highest bid
    (map-set property-highest-bid
      { property-id: property-id }
      {
        bid-id: bid-id,
        amount: amount,
        bidder: bidder
      }
    )

    ;; Update bid count
    (map-set property-bid-count
      { property-id: property-id }
      { count: (+ (get count bid-count) u1) }
    )

    ;; Track bidder's bids
    (map-set bidder-property-bids
      { bidder: bidder, property-id: property-id, index: (get count bidder-count) }
      { bid-id: bid-id }
    )

    (map-set bidder-property-bid-count
      { bidder: bidder, property-id: property-id }
      { count: (+ (get count bidder-count) u1) }
    )

    ;; Update bidder total
    (map-set bidder-property-total
      { bidder: bidder, property-id: property-id }
      { total: (+ (get total bidder-total) amount) }
    )

    (var-set total-bids bid-id)
    (ok bid-id)
  )
)

(define-public (withdraw-bid (bid-id uint))
  (let
    (
      (bid (unwrap! (map-get? bids { bid-id: bid-id }) err-bid-not-found))
      (property-id (get property-id bid))
      (current-highest (map-get? property-highest-bid { property-id: property-id }))
    )
    ;; Only bidder can withdraw their own bid
    (asserts! (is-eq tx-sender (get bidder bid)) err-not-authorized)

    ;; Cannot withdraw if already withdrawn
    (asserts! (not (get withdrawn bid)) err-already-withdrawn)

    ;; Cannot withdraw if it's the current highest bid
    (match current-highest
      highest
        (asserts! (not (is-eq bid-id (get bid-id highest))) err-cannot-withdraw-winning)
      true
    )

    ;; Mark bid as withdrawn
    (map-set bids
      { bid-id: bid-id }
      (merge bid { withdrawn: true })
    )

    (ok true)
  )
)

(define-public (finalize-auction (property-id uint))
  (let
    (
      (highest-bid-info (unwrap! (map-get? property-highest-bid { property-id: property-id }) err-property-not-found))
      (current-time stacks-block-height)
    )
    ;; Store winner information
    (map-set auction-winners
      { property-id: property-id }
      {
        winner: (get bidder highest-bid-info),
        winning-bid: (get amount highest-bid-info),
        finalized-at: current-time
      }
    )
    (ok {
      winner: (get bidder highest-bid-info),
      winning-bid: (get amount highest-bid-info)
    })
  )
)

(define-public (get-bidder-refund-amount (bidder principal) (property-id uint))
  (let
    (
      (bidder-total (default-to { total: u0 } (map-get? bidder-property-total { bidder: bidder, property-id: property-id })))
      (is-winner (is-winning-bidder property-id bidder))
    )
    (if is-winner
      (ok u0)
      (ok (get total bidder-total))
    )
  )
)

;; title: bid-engine
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

