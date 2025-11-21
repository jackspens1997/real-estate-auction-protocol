;; Auction Listing Contract
;; Manages property registration and auction configuration for decentralized real estate auctions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-property-not-found (err u101))
(define-constant err-property-exists (err u102))
(define-constant err-invalid-price (err u103))
(define-constant err-invalid-duration (err u104))
(define-constant err-auction-not-active (err u105))
(define-constant err-auction-ended (err u106))
(define-constant err-not-seller (err u107))
(define-constant err-invalid-status (err u108))

;; Auction status constants
(define-constant status-pending u0)
(define-constant status-active u1)
(define-constant status-completed u2)
(define-constant status-cancelled u3)

;; Data Variables
(define-data-var property-count uint u0)

;; Property listing structure
(define-map properties
  { property-id: uint }
  {
    seller: principal,
    title: (string-ascii 100),
    description: (string-utf8 500),
    location: (string-ascii 200),
    starting-price: uint,
    reserve-price: uint,
    auction-start: uint,
    auction-end: uint,
    status: uint,
    created-at: uint
  }
)

;; Property metadata mapping
(define-map property-metadata
  { property-id: uint }
  {
    property-type: (string-ascii 50),
    size-sqft: uint,
    bedrooms: uint,
    bathrooms: uint,
    year-built: uint,
    image-url: (string-ascii 256)
  }
)

;; Seller properties mapping
(define-map seller-properties
  { seller: principal, index: uint }
  { property-id: uint }
)

(define-map seller-property-count
  { seller: principal }
  { count: uint }
)

;; Read-only functions

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-property-metadata (property-id uint))
  (map-get? property-metadata { property-id: property-id })
)

(define-read-only (get-property-count)
  (ok (var-get property-count))
)

(define-read-only (get-seller-property-count (seller principal))
  (ok (default-to { count: u0 } (map-get? seller-property-count { seller: seller })))
)

(define-read-only (is-auction-active (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property
      (let
        ((current-time stacks-block-height))
        (and
          (is-eq (get status property) status-active)
          (>= current-time (get auction-start property))
          (< current-time (get auction-end property))
        )
      )
    false
  )
)

(define-read-only (get-auction-time-remaining (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property
      (let
        ((current-time stacks-block-height)
         (end-time (get auction-end property)))
        (if (> end-time current-time)
          (ok (- end-time current-time))
          (ok u0)
        )
      )
    err-property-not-found
  )
)

;; Public functions

(define-public (register-property
    (title (string-ascii 100))
    (description (string-utf8 500))
    (location (string-ascii 200))
    (starting-price uint)
    (reserve-price uint)
    (duration uint)
  )
  (let
    (
      (property-id (+ (var-get property-count) u1))
      (seller tx-sender)
      (current-time stacks-block-height)
      (seller-count (default-to { count: u0 } (map-get? seller-property-count { seller: seller })))
    )
    (asserts! (> starting-price u0) err-invalid-price)
    (asserts! (>= reserve-price starting-price) err-invalid-price)
    (asserts! (> duration u0) err-invalid-duration)

    ;; Store property details
    (map-set properties
      { property-id: property-id }
      {
        seller: seller,
        title: title,
        description: description,
        location: location,
        starting-price: starting-price,
        reserve-price: reserve-price,
        auction-start: u0,
        auction-end: u0,
        status: status-pending,
        created-at: current-time
      }
    )

    ;; Update seller mappings
    (map-set seller-properties
      { seller: seller, index: (get count seller-count) }
      { property-id: property-id }
    )
    (map-set seller-property-count
      { seller: seller }
      { count: (+ (get count seller-count) u1) }
    )

    (var-set property-count property-id)
    (ok property-id)
  )
)

(define-public (set-property-metadata
    (property-id uint)
    (property-type (string-ascii 50))
    (size-sqft uint)
    (bedrooms uint)
    (bathrooms uint)
    (year-built uint)
    (image-url (string-ascii 256))
  )
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) err-property-not-found))
    )
    (asserts! (is-eq tx-sender (get seller property)) err-not-seller)

    (map-set property-metadata
      { property-id: property-id }
      {
        property-type: property-type,
        size-sqft: size-sqft,
        bedrooms: bedrooms,
        bathrooms: bathrooms,
        year-built: year-built,
        image-url: image-url
      }
    )
    (ok true)
  )
)

(define-public (start-auction (property-id uint) (duration uint))
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) err-property-not-found))
      (current-time stacks-block-height)
    )
    (asserts! (is-eq tx-sender (get seller property)) err-not-seller)
    (asserts! (is-eq (get status property) status-pending) err-invalid-status)
    (asserts! (> duration u0) err-invalid-duration)

    (map-set properties
      { property-id: property-id }
      (merge property {
        auction-start: current-time,
        auction-end: (+ current-time duration),
        status: status-active
      })
    )
    (ok true)
  )
)

(define-public (complete-auction (property-id uint))
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) err-property-not-found))
    )
    (asserts! (is-eq tx-sender (get seller property)) err-not-seller)
    (asserts! (is-eq (get status property) status-active) err-invalid-status)
    (asserts! (>= stacks-block-height (get auction-end property)) err-auction-not-active)

    (map-set properties
      { property-id: property-id }
      (merge property { status: status-completed })
    )
    (ok true)
  )
)

(define-public (cancel-auction (property-id uint))
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) err-property-not-found))
    )
    (asserts! (is-eq tx-sender (get seller property)) err-not-seller)
    (asserts! (or
      (is-eq (get status property) status-pending)
      (is-eq (get status property) status-active)
    ) err-invalid-status)

    (map-set properties
      { property-id: property-id }
      (merge property { status: status-cancelled })
    )
    (ok true)
  )
)

;; title: auction-listing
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

