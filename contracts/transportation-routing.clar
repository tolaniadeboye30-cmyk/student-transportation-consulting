;; Student Transportation Routing Smart Contract
;; Manages route optimization, safety assessments, and fleet coordination

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ROUTE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_CAPACITY (err u102))
(define-constant ERR_VEHICLE_NOT_FOUND (err u103))
(define-constant ERR_INVALID_DISTANCE (err u104))

;; Data variables
(define-data-var next-route-id uint u0)
(define-data-var next-vehicle-id uint u0)

;; Data maps
(define-map transportation-routes
  { route-id: uint }
  {
    route-name: (string-ascii 100),
    origin: (string-ascii 150),
    destination: (string-ascii 150),
    distance-miles: uint,
    student-capacity: uint,
    current-passengers: uint,
    safety-rating: uint,
    efficiency-score: uint,
    active: bool,
    operator: principal
  }
)

(define-map fleet-vehicles
  { vehicle-id: uint }
  {
    vehicle-type: (string-ascii 50),
    capacity: uint,
    fuel-efficiency: uint,
    maintenance-status: (string-ascii 20),
    assigned-route: (optional uint),
    safety-certified: bool,
    operator: principal
  }
)

(define-map route-analytics
  { route-id: uint }
  {
    total-trips: uint,
    fuel-cost: uint,
    maintenance-cost: uint,
    safety-incidents: uint,
    on-time-percentage: uint
  }
)

;; Public functions

;; Create a new transportation route
(define-public (create-route (route-name (string-ascii 100)) (origin (string-ascii 150)) (destination (string-ascii 150)) (distance-miles uint) (student-capacity uint))
  (let
    (
      (route-id (var-get next-route-id))
    )
    (asserts! (> distance-miles u0) ERR_INVALID_DISTANCE)
    (asserts! (> student-capacity u0) ERR_INVALID_CAPACITY)
    (map-set transportation-routes
      { route-id: route-id }
      {
        route-name: route-name,
        origin: origin,
        destination: destination,
        distance-miles: distance-miles,
        student-capacity: student-capacity,
        current-passengers: u0,
        safety-rating: u85,
        efficiency-score: u0,
        active: true,
        operator: tx-sender
      }
    )
    (map-set route-analytics
      { route-id: route-id }
      {
        total-trips: u0,
        fuel-cost: u0,
        maintenance-cost: u0,
        safety-incidents: u0,
        on-time-percentage: u100
      }
    )
    (var-set next-route-id (+ route-id u1))
    (ok route-id)
  )
)

;; Add vehicle to fleet
(define-public (add-fleet-vehicle (vehicle-type (string-ascii 50)) (capacity uint) (fuel-efficiency uint))
  (let
    (
      (vehicle-id (var-get next-vehicle-id))
    )
    (asserts! (> capacity u0) ERR_INVALID_CAPACITY)
    (map-set fleet-vehicles
      { vehicle-id: vehicle-id }
      {
        vehicle-type: vehicle-type,
        capacity: capacity,
        fuel-efficiency: fuel-efficiency,
        maintenance-status: "operational",
        assigned-route: none,
        safety-certified: true,
        operator: tx-sender
      }
    )
    (var-set next-vehicle-id (+ vehicle-id u1))
    (ok vehicle-id)
  )
)

;; Assign vehicle to route
(define-public (assign-vehicle-to-route (vehicle-id uint) (route-id uint))
  (let
    (
      (vehicle (unwrap! (map-get? fleet-vehicles { vehicle-id: vehicle-id }) ERR_VEHICLE_NOT_FOUND))
      (route (unwrap! (map-get? transportation-routes { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
    )
    (asserts! (is-eq (get operator vehicle) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get operator route) tx-sender) ERR_UNAUTHORIZED)
    (map-set fleet-vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle { assigned-route: (some route-id) })
    )
    (ok true)
  )
)

;; Update route efficiency metrics
(define-public (update-route-efficiency (route-id uint) (efficiency-score uint) (passenger-count uint))
  (let
    (
      (route (unwrap! (map-get? transportation-routes { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
    )
    (asserts! (is-eq (get operator route) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= passenger-count (get student-capacity route)) ERR_INVALID_CAPACITY)
    (map-set transportation-routes
      { route-id: route-id }
      (merge route {
        efficiency-score: efficiency-score,
        current-passengers: passenger-count
      })
    )
    (ok true)
  )
)

;; Update safety assessment
(define-public (update-safety-rating (route-id uint) (safety-rating uint) (incident-count uint))
  (let
    (
      (route (unwrap! (map-get? transportation-routes { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
      (analytics (unwrap! (map-get? route-analytics { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
    )
    (asserts! (is-eq (get operator route) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= safety-rating u100) ERR_INVALID_CAPACITY)
    (map-set transportation-routes
      { route-id: route-id }
      (merge route { safety-rating: safety-rating })
    )
    (map-set route-analytics
      { route-id: route-id }
      (merge analytics { safety-incidents: incident-count })
    )
    (ok true)
  )
)

;; Record trip and costs
(define-public (record-trip-data (route-id uint) (fuel-cost uint) (maintenance-cost uint) (on-time bool))
  (let
    (
      (route (unwrap! (map-get? transportation-routes { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
      (analytics (unwrap! (map-get? route-analytics { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
      (new-trip-count (+ (get total-trips analytics) u1))
      (current-on-time (get on-time-percentage analytics))
      (new-on-time (if on-time 
                      (if (> new-trip-count u1)
                          (/ (+ (* current-on-time (- new-trip-count u1)) u100) new-trip-count)
                          u100)
                      (if (> new-trip-count u1)
                          (/ (* current-on-time (- new-trip-count u1)) new-trip-count)
                          u0)))
    )
    (asserts! (is-eq (get operator route) tx-sender) ERR_UNAUTHORIZED)
    (map-set route-analytics
      { route-id: route-id }
      {
        total-trips: new-trip-count,
        fuel-cost: (+ (get fuel-cost analytics) fuel-cost),
        maintenance-cost: (+ (get maintenance-cost analytics) maintenance-cost),
        safety-incidents: (get safety-incidents analytics),
        on-time-percentage: new-on-time
      }
    )
    (ok true)
  )
)

;; Read-only functions

;; Get route details
(define-read-only (get-route (route-id uint))
  (map-get? transportation-routes { route-id: route-id })
)

;; Get vehicle details
(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? fleet-vehicles { vehicle-id: vehicle-id })
)

;; Get route analytics
(define-read-only (get-route-analytics (route-id uint))
  (map-get? route-analytics { route-id: route-id })
)

;; Get total routes count
(define-read-only (get-total-routes)
  (var-get next-route-id)
)

;; Get total vehicles count
(define-read-only (get-total-vehicles)
  (var-get next-vehicle-id)
)

;; Check route capacity utilization
(define-read-only (get-capacity-utilization (route-id uint))
  (match (map-get? transportation-routes { route-id: route-id })
    route (/ (* (get current-passengers route) u100) (get student-capacity route))
    u0
  )
)

