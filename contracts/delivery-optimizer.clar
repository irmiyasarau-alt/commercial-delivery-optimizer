;; Commercial Delivery Optimizer Smart Contract
;; A freight coordination system with route planning, load optimization, 
;; delivery confirmation, and customer communication features

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ROUTE-NOT-FOUND (err u101))
(define-constant ERR-SHIPMENT-NOT-FOUND (err u102))
(define-constant ERR-INVALID-CAPACITY (err u103))
(define-constant ERR-ROUTE-FULL (err u104))
(define-constant ERR-ALREADY-DELIVERED (err u105))
(define-constant ERR-INVALID-STATUS (err u106))

;; Data Variables
(define-data-var next-route-id uint u1)
(define-data-var next-shipment-id uint u1)

;; Data Maps

;; Routes: Define delivery routes with capacity and optimization parameters
(define-map routes
  { route-id: uint }
  {
    owner: principal,
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    max-capacity: uint,
    current-load: uint,
    estimated-duration: uint, ;; in hours
    cost-per-unit: uint,
    status: (string-ascii 20), ;; "active", "completed", "cancelled"
    created-at: uint
  }
)

;; Shipments: Individual delivery items assigned to routes
(define-map shipments
  { shipment-id: uint }
  {
    route-id: uint,
    sender: principal,
    recipient: principal,
    weight: uint,
    value: uint,
    pickup-address: (string-ascii 200),
    delivery-address: (string-ascii 200),
    status: (string-ascii 20), ;; "pending", "in-transit", "delivered", "cancelled"
    created-at: uint,
    delivered-at: (optional uint),
    delivery-proof: (optional (string-ascii 100))
  }
)

;; Customer Communications: Track messages and updates
(define-map customer-messages
  { message-id: uint }
  {
    shipment-id: uint,
    sender: principal,
    recipient: principal,
    message: (string-ascii 500),
    timestamp: uint,
    message-type: (string-ascii 20) ;; "update", "notification", "alert"
  }
)

(define-data-var next-message-id uint u1)

;; Route Management Functions

;; Create a new delivery route
(define-public (create-route (origin (string-ascii 100)) 
                           (destination (string-ascii 100))
                           (max-capacity uint)
                           (estimated-duration uint)
                           (cost-per-unit uint))
  (let ((route-id (var-get next-route-id)))
    (if (> max-capacity u0)
      (begin
        (map-set routes
          { route-id: route-id }
          {
            owner: tx-sender,
            origin: origin,
            destination: destination,
            max-capacity: max-capacity,
            current-load: u0,
            estimated-duration: estimated-duration,
            cost-per-unit: cost-per-unit,
            status: "active",
            created-at: stacks-block-height
          }
        )
        (var-set next-route-id (+ route-id u1))
        (ok route-id)
      )
      ERR-INVALID-CAPACITY
    )
  )
)

;; Update route status
(define-public (update-route-status (route-id uint) (new-status (string-ascii 20)))
  (match (map-get? routes { route-id: route-id })
    route-info 
      (if (is-eq (get owner route-info) tx-sender)
        (begin
          (map-set routes
            { route-id: route-id }
            (merge route-info { status: new-status })
          )
          (ok true)
        )
        ERR-NOT-AUTHORIZED
      )
    ERR-ROUTE-NOT-FOUND
  )
)

;; Shipment Management Functions

;; Create a new shipment and assign to route with load optimization
(define-public (create-shipment (route-id uint)
                              (recipient principal)
                              (weight uint)
                              (value uint)
                              (pickup-address (string-ascii 200))
                              (delivery-address (string-ascii 200)))
  (match (map-get? routes { route-id: route-id })
    route-info
      (if (and (is-eq (get status route-info) "active")
               (<= (+ (get current-load route-info) weight) (get max-capacity route-info)))
        (let ((shipment-id (var-get next-shipment-id)))
          ;; Create shipment
          (map-set shipments
            { shipment-id: shipment-id }
            {
              route-id: route-id,
              sender: tx-sender,
              recipient: recipient,
              weight: weight,
              value: value,
              pickup-address: pickup-address,
              delivery-address: delivery-address,
              status: "pending",
              created-at: stacks-block-height,
              delivered-at: none,
              delivery-proof: none
            }
          )
          ;; Update route load
          (map-set routes
            { route-id: route-id }
            (merge route-info { current-load: (+ (get current-load route-info) weight) })
          )
          (var-set next-shipment-id (+ shipment-id u1))
          (ok shipment-id)
        )
        ERR-ROUTE-FULL
      )
    ERR-ROUTE-NOT-FOUND
  )
)

;; Update shipment status
(define-public (update-shipment-status (shipment-id uint) (new-status (string-ascii 20)))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment-info
      (match (map-get? routes { route-id: (get route-id shipment-info) })
        route-info
          (if (is-eq (get owner route-info) tx-sender)
            (begin
              (map-set shipments
                { shipment-id: shipment-id }
                (merge shipment-info { status: new-status })
              )
              (ok true)
            )
            ERR-NOT-AUTHORIZED
          )
        ERR-ROUTE-NOT-FOUND
      )
    ERR-SHIPMENT-NOT-FOUND
  )
)

;; Delivery Confirmation Functions

;; Confirm delivery with proof
(define-public (confirm-delivery (shipment-id uint) (delivery-proof (string-ascii 100)))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment-info
      (if (and (is-eq (get status shipment-info) "in-transit")
               (match (map-get? routes { route-id: (get route-id shipment-info) })
                 route-info (is-eq (get owner route-info) tx-sender)
                 false
               ))
        (begin
          (map-set shipments
            { shipment-id: shipment-id }
            (merge shipment-info {
              status: "delivered",
              delivered-at: (some stacks-block-height),
              delivery-proof: (some delivery-proof)
            })
          )
          ;; Send notification to recipient
          (send-customer-message shipment-id 
                               (get recipient shipment-info)
                               "Your shipment has been delivered successfully!"
                               "notification")
        )
        ERR-NOT-AUTHORIZED
      )
    ERR-SHIPMENT-NOT-FOUND
  )
)

;; Customer Communication Functions

;; Send message to customer
(define-public (send-customer-message (shipment-id uint)
                                    (recipient principal)
                                    (message (string-ascii 500))
                                    (message-type (string-ascii 20)))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment-info
      (if (or (is-eq tx-sender (get sender shipment-info))
              (is-eq tx-sender (get recipient shipment-info))
              (match (map-get? routes { route-id: (get route-id shipment-info) })
                route-info (is-eq tx-sender (get owner route-info))
                false
              ))
        (let ((message-id (var-get next-message-id)))
          (map-set customer-messages
            { message-id: message-id }
            {
              shipment-id: shipment-id,
              sender: tx-sender,
              recipient: recipient,
              message: message,
              timestamp: stacks-block-height,
              message-type: message-type
            }
          )
          (var-set next-message-id (+ message-id u1))
          (ok message-id)
        )
        ERR-NOT-AUTHORIZED
      )
    ERR-SHIPMENT-NOT-FOUND
  )
)

;; Read-Only Functions

;; Get route information
(define-read-only (get-route (route-id uint))
  (map-get? routes { route-id: route-id })
)

;; Get shipment information
(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

;; Get customer message
(define-read-only (get-customer-message (message-id uint))
  (map-get? customer-messages { message-id: message-id })
)

;; Calculate route efficiency (load utilization percentage)
(define-read-only (get-route-efficiency (route-id uint))
  (match (map-get? routes { route-id: route-id })
    route-info
      (if (> (get max-capacity route-info) u0)
        (some (/ (* (get current-load route-info) u100) (get max-capacity route-info)))
        none
      )
    none
  )
)

;; Get total shipments for a route
(define-read-only (get-next-route-id)
  (var-get next-route-id)
)

(define-read-only (get-next-shipment-id)
  (var-get next-shipment-id)
)

(define-read-only (get-next-message-id)
  (var-get next-message-id)
)
