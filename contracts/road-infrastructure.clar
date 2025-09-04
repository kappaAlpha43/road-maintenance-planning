;; title: road-infrastructure
;; Infrastructure management system for road maintenance planning with condition monitoring,
;; repair prioritization, and contractor coordination for public works departments.

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ROAD-NOT-FOUND (err u101))
(define-constant ERR-INVALID-CONDITION (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-PRIORITY (err u104))
(define-constant ERR-CONTRACTOR-NOT-FOUND (err u105))
(define-constant ERR-WORK-ORDER-NOT-FOUND (err u106))

(define-constant OWNER tx-sender)

;; Road condition levels: 1=Excellent, 2=Good, 3=Fair, 4=Poor, 5=Critical
(define-constant CONDITION-EXCELLENT u1)
(define-constant CONDITION-GOOD u2)
(define-constant CONDITION-FAIR u3)
(define-constant CONDITION-POOR u4)
(define-constant CONDITION-CRITICAL u5)

;; Priority levels: 1=Low, 2=Medium, 3=High, 4=Emergency
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-EMERGENCY u4)

;; data vars
(define-data-var next-road-id uint u1)
(define-data-var next-work-order-id uint u1)
(define-data-var next-contractor-id uint u1)

;; data maps
;; Road registry with condition monitoring
(define-map roads 
  { road-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    length-meters: uint,
    condition: uint,
    last-inspection: uint,
    maintenance-budget: uint,
    created-by: principal,
    created-at: uint
  }
)

;; Contractor registry
(define-map contractors
  { contractor-id: uint }
  {
    name: (string-ascii 100),
    specialties: (string-ascii 200),
    rating: uint,
    active: bool,
    registered-by: principal,
    registered-at: uint
  }
)

;; Work orders for maintenance tasks
(define-map work-orders
  { work-order-id: uint }
  {
    road-id: uint,
    description: (string-ascii 500),
    priority: uint,
    estimated-cost: uint,
    assigned-contractor: (optional uint),
    status: (string-ascii 20),
    created-by: principal,
    created-at: uint,
    target-completion: uint
  }
)

;; Track road condition history
(define-map condition-history
  { road-id: uint, inspection-date: uint }
  {
    previous-condition: uint,
    new-condition: uint,
    inspector: principal,
    notes: (string-ascii 300)
  }
)

;; private functions
(define-private (is-valid-condition (condition uint))
  (and (>= condition CONDITION-EXCELLENT) (<= condition CONDITION-CRITICAL))
)

(define-private (is-valid-priority (priority uint))
  (and (>= priority PRIORITY-LOW) (<= priority PRIORITY-EMERGENCY))
)

(define-private (calculate-priority-from-condition (condition uint))
  (if (is-eq condition CONDITION-CRITICAL)
      PRIORITY-EMERGENCY
      (if (is-eq condition CONDITION-POOR)
          PRIORITY-HIGH
          (if (is-eq condition CONDITION-FAIR)
              PRIORITY-MEDIUM
              PRIORITY-LOW))))

;; public functions

;; Register a new road in the system
(define-public (register-road (name (string-ascii 100)) (location (string-ascii 200)) 
                             (length-meters uint) (initial-condition uint) (budget uint))
  (let ((road-id (var-get next-road-id)))
    (asserts! (is-valid-condition initial-condition) ERR-INVALID-CONDITION)
    (asserts! (> length-meters u0) (err u107))
    (asserts! (> budget u0) (err u108))
    
    (map-set roads
      { road-id: road-id }
      {
        name: name,
        location: location,
        length-meters: length-meters,
        condition: initial-condition,
        last-inspection: stacks-block-height,
        maintenance-budget: budget,
        created-by: tx-sender,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-road-id (+ road-id u1))
    (ok road-id)
  )
)

;; Update road condition after inspection
(define-public (update-road-condition (road-id uint) (new-condition uint) (notes (string-ascii 300)))
  (let ((road-data (unwrap! (map-get? roads { road-id: road-id }) ERR-ROAD-NOT-FOUND)))
    (asserts! (is-valid-condition new-condition) ERR-INVALID-CONDITION)
    
    ;; Record condition history
    (map-set condition-history
      { road-id: road-id, inspection-date: stacks-block-height }
      {
        previous-condition: (get condition road-data),
        new-condition: new-condition,
        inspector: tx-sender,
        notes: notes
      }
    )
    
    ;; Update road record
    (map-set roads
      { road-id: road-id }
      (merge road-data {
        condition: new-condition,
        last-inspection: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Register a contractor
(define-public (register-contractor (name (string-ascii 100)) (specialties (string-ascii 200)) (rating uint))
  (let ((contractor-id (var-get next-contractor-id)))
    (asserts! (<= rating u10) (err u109)) ;; Rating should be 1-10
    (asserts! (>= rating u1) (err u109))
    
    (map-set contractors
      { contractor-id: contractor-id }
      {
        name: name,
        specialties: specialties,
        rating: rating,
        active: true,
        registered-by: tx-sender,
        registered-at: stacks-block-height
      }
    )
    
    (var-set next-contractor-id (+ contractor-id u1))
    (ok contractor-id)
  )
)

;; Create a work order for maintenance
(define-public (create-work-order (road-id uint) (description (string-ascii 500)) 
                                 (priority uint) (estimated-cost uint) (target-completion uint))
  (let ((work-order-id (var-get next-work-order-id))
        (road-exists (is-some (map-get? roads { road-id: road-id }))))
    
    (asserts! road-exists ERR-ROAD-NOT-FOUND)
    (asserts! (is-valid-priority priority) ERR-INVALID-PRIORITY)
    (asserts! (> estimated-cost u0) (err u110))
    (asserts! (> target-completion stacks-block-height) (err u111))
    
    (map-set work-orders
      { work-order-id: work-order-id }
      {
        road-id: road-id,
        description: description,
        priority: priority,
        estimated-cost: estimated-cost,
        assigned-contractor: none,
        status: "pending",
        created-by: tx-sender,
        created-at: stacks-block-height,
        target-completion: target-completion
      }
    )
    
    (var-set next-work-order-id (+ work-order-id u1))
    (ok work-order-id)
  )
)

;; Assign contractor to work order
(define-public (assign-contractor (work-order-id uint) (contractor-id uint))
  (let ((work-order (unwrap! (map-get? work-orders { work-order-id: work-order-id }) ERR-WORK-ORDER-NOT-FOUND))
        (contractor (unwrap! (map-get? contractors { contractor-id: contractor-id }) ERR-CONTRACTOR-NOT-FOUND)))
    
    (asserts! (get active contractor) (err u112))
    (asserts! (is-eq (get status work-order) "pending") (err u113))
    
    (map-set work-orders
      { work-order-id: work-order-id }
      (merge work-order {
        assigned-contractor: (some contractor-id),
        status: "assigned"
      })
    )
    
    (ok true)
  )
)

;; Update work order status
(define-public (update-work-order-status (work-order-id uint) (new-status (string-ascii 20)))
  (let ((work-order (unwrap! (map-get? work-orders { work-order-id: work-order-id }) ERR-WORK-ORDER-NOT-FOUND)))
    (map-set work-orders
      { work-order-id: work-order-id }
      (merge work-order { status: new-status })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-road (road-id uint))
  (map-get? roads { road-id: road-id })
)

(define-read-only (get-contractor (contractor-id uint))
  (map-get? contractors { contractor-id: contractor-id })
)

(define-read-only (get-work-order (work-order-id uint))
  (map-get? work-orders { work-order-id: work-order-id })
)

(define-read-only (get-condition-history (road-id uint) (inspection-date uint))
  (map-get? condition-history { road-id: road-id, inspection-date: inspection-date })
)

(define-read-only (get-current-road-id)
  (var-get next-road-id)
)

(define-read-only (get-current-work-order-id)
  (var-get next-work-order-id)
)

(define-read-only (get-current-contractor-id)
  (var-get next-contractor-id)
)
