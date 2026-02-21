;; title: drone_delivery_route_management
;; version: 1.0.0
;; summary: Smart contract for Drone Delivery Route Management

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-ROUTE (err u400))
(define-constant ERR-ROUTE-ACTIVE (err u409))
(define-constant ERR-INSUFFICIENT-CAPACITY (err u422))
(define-constant ERR-INVALID-STATUS (err u403))

(define-data-var next-route-id uint u0)
(define-data-var total-routes uint u0)
(define-data-var active-deliveries uint u0)

(define-map routes
  { route-id: uint }
  {
    route-name: (string-ascii 64),
    origin: (string-ascii 128),
    destination: (string-ascii 128),
    distance-km: uint,
    estimated-time-minutes: uint,
    max-capacity-kg: uint,
    status: (string-ascii 16),
    created-at: uint,
    last-updated: uint,
    drone-assigned: (optional principal),
    current-load-kg: uint
  }
)

(define-map route-checkpoints
  { route-id: uint, checkpoint-index: uint }
  {
    checkpoint-name: (string-ascii 64),
    latitude: int,
    longitude: int,
    sequence: uint,
    arrival-window-minutes: uint
  }
)

(define-map drone-assignments
  { drone-id: principal }
  {
    assigned-route-id: uint,
    assignment-time: uint,
    status: (string-ascii 16),
    deliveries-completed: uint,
    last-location: (string-ascii 128)
  }
)

(define-map delivery-logs
  { delivery-id: uint }
  {
    route-id: uint,
    drone-id: principal,
    package-weight-kg: uint,
    delivery-status: (string-ascii 16),
    scheduled-time: uint,
    actual-delivery-time: (optional uint),
    recipient: (string-ascii 128)
  }
)

(define-read-only (get-route (route-id uint))
  (map-get? routes { route-id: route-id })
)

(define-read-only (get-route-checkpoint (route-id uint) (checkpoint-index uint))
  (map-get? route-checkpoints { route-id: route-id, checkpoint-index: checkpoint-index })
)

(define-read-only (get-drone-assignment (drone-id principal))
  (map-get? drone-assignments { drone-id: drone-id })
)

(define-read-only (get-delivery-log (delivery-id uint))
  (map-get? delivery-logs { delivery-id: delivery-id })
)

(define-read-only (get-total-routes)
  (var-get total-routes)
)

(define-read-only (get-active-deliveries)
  (var-get active-deliveries)
)

(define-public (create-route (route-name (string-ascii 64)) (origin (string-ascii 128)) (destination (string-ascii 128)) (distance-km uint) (estimated-time-minutes uint) (max-capacity-kg uint))
  (let
    ((route-id (var-get next-route-id)))
    (asserts! (> max-capacity-kg u0) ERR-INVALID-ROUTE)
    (asserts! (> distance-km u0) ERR-INVALID-ROUTE)
    (map-set routes
      { route-id: route-id }
      {
        route-name: route-name,
        origin: origin,
        destination: destination,
        distance-km: distance-km,
        estimated-time-minutes: estimated-time-minutes,
        max-capacity-kg: max-capacity-kg,
        status: "available",
        created-at: burn-block-height,
        last-updated: burn-block-height,
        drone-assigned: none,
        current-load-kg: u0
      }
    )
    (var-set next-route-id (+ route-id u1))
    (var-set total-routes (+ (var-get total-routes) u1))
    (ok route-id)
  )
)

(define-public (add-checkpoint (route-id uint) (checkpoint-name (string-ascii 64)) (latitude int) (longitude int) (sequence uint) (arrival-window-minutes uint))
  (let
    ((route (map-get? routes { route-id: route-id })))
    (asserts! (is-some route) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set route-checkpoints
      { route-id: route-id, checkpoint-index: sequence }
      {
        checkpoint-name: checkpoint-name,
        latitude: latitude,
        longitude: longitude,
        sequence: sequence,
        arrival-window-minutes: arrival-window-minutes
      }
    )
    (ok true)
  )
)

(define-public (assign-drone-to-route (route-id uint) (drone-id principal))
  (let
    ((route (map-get? routes { route-id: route-id }))
     (existing-assignment (map-get? drone-assignments { drone-id: drone-id })))
    (asserts! (is-some route) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-none existing-assignment) ERR-ROUTE-ACTIVE)
    (map-set routes
      { route-id: route-id }
      (merge (unwrap! route ERR-NOT-FOUND) {
        drone-assigned: (some drone-id),
        status: "assigned",
        last-updated: burn-block-height
      })
    )
    (map-set drone-assignments
      { drone-id: drone-id }
      {
        assigned-route-id: route-id,
        assignment-time: burn-block-height,
        status: "assigned",
        deliveries-completed: u0,
        last-location: "depot"
      }
    )
    (ok true)
  )
)

(define-public (add-delivery (route-id uint) (drone-id principal) (package-weight-kg uint) (recipient (string-ascii 128)))
  (let
    ((route (map-get? routes { route-id: route-id }))
     (delivery-id (+ (var-get active-deliveries) u1)))
    (asserts! (is-some route) ERR-NOT-FOUND)
    (let ((route-data (unwrap! route ERR-NOT-FOUND)))
      (asserts! (is-eq (some drone-id) (get drone-assigned route-data)) ERR-UNAUTHORIZED)
      (asserts! (<= (+ (get current-load-kg route-data) package-weight-kg) (get max-capacity-kg route-data)) ERR-INSUFFICIENT-CAPACITY)
      (map-set delivery-logs
        { delivery-id: delivery-id }
        {
          route-id: route-id,
          drone-id: drone-id,
          package-weight-kg: package-weight-kg,
          delivery-status: "pending",
          scheduled-time: burn-block-height,
          actual-delivery-time: none,
          recipient: recipient
        }
      )
      (map-set routes
        { route-id: route-id }
        (merge route-data {
          current-load-kg: (+ (get current-load-kg route-data) package-weight-kg),
          last-updated: burn-block-height
        })
      )
      (var-set active-deliveries delivery-id)
      (ok delivery-id)
    )
  )
)

(define-public (complete-delivery (delivery-id uint))
  (let
    ((delivery (map-get? delivery-logs { delivery-id: delivery-id })))
    (asserts! (is-some delivery) ERR-NOT-FOUND)
    (let ((delivery-data (unwrap! delivery ERR-NOT-FOUND)))
      (asserts! (is-eq (get delivery-status delivery-data) "pending") ERR-INVALID-STATUS)
      (map-set delivery-logs
        { delivery-id: delivery-id }
        (merge delivery-data {
          delivery-status: "completed",
          actual-delivery-time: (some burn-block-height)
        })
      )
      (let ((route (map-get? routes { route-id: (get route-id delivery-data) })))
        (match route
          route-data
          (map-set routes
            { route-id: (get route-id delivery-data) }
            (merge route-data {
              current-load-kg: (if (>= (get current-load-kg route-data) (get package-weight-kg delivery-data))
                                 (- (get current-load-kg route-data) (get package-weight-kg delivery-data))
                                 u0),
              last-updated: burn-block-height
            })
          )
          false
        )
      )
      (let ((drone-assignment (map-get? drone-assignments { drone-id: (get drone-id delivery-data) })))
        (match drone-assignment
          assignment-data
          (map-set drone-assignments
            { drone-id: (get drone-id delivery-data) }
            (merge assignment-data {
              deliveries-completed: (+ (get deliveries-completed assignment-data) u1)
            })
          )
          false
        )
      )
      (ok true)
    )
  )
)

(define-public (update-drone-location (drone-id principal) (new-location (string-ascii 128)))
  (let
    ((assignment (map-get? drone-assignments { drone-id: drone-id })))
    (asserts! (is-some assignment) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender drone-id) ERR-UNAUTHORIZED)
    (let ((assignment-data (unwrap! assignment ERR-NOT-FOUND)))
      (map-set drone-assignments
        { drone-id: drone-id }
        (merge assignment-data {
          last-location: new-location
        })
      )
      (ok true)
    )
  )
)

(define-public (deactivate-route (route-id uint))
  (let
    ((route (map-get? routes { route-id: route-id })))
    (asserts! (is-some route) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (let ((route-data (unwrap! route ERR-NOT-FOUND)))
      (asserts! (not (is-eq (get status route-data) "active")) ERR-ROUTE-ACTIVE)
      (map-set routes
        { route-id: route-id }
        (merge route-data {
          status: "inactive",
          last-updated: burn-block-height
        })
      )
      (ok true)
    )
  )
)
