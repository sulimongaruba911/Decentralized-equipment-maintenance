;; Maintenance Scheduler Coordinator Contract
;; Coordinates preventive maintenance with IoT tracking, scheduling, parts ordering, and verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-already-scheduled (err u105))

;; Equipment status
(define-constant status-operational u1)
(define-constant status-maintenance-due u2)
(define-constant status-maintenance-scheduled u3)
(define-constant status-under-maintenance u4)
(define-constant status-offline u5)

;; Maintenance priority
(define-constant priority-low u1)
(define-constant priority-medium u2)
(define-constant priority-high u3)
(define-constant priority-critical u4)

;; Work order status
(define-constant work-pending u1)
(define-constant work-scheduled u2)
(define-constant work-in-progress u3)
(define-constant work-completed u4)
(define-constant work-verified u5)

;; Data Variables
(define-data-var equipment-nonce uint u0)
(define-data-var work-order-nonce uint u0)
(define-data-var parts-order-nonce uint u0)
(define-data-var maintenance-record-nonce uint u0)

;; Equipment Registry
(define-map equipment
  { equipment-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    model: (string-ascii 100),
    location: (string-ascii 100),
    status: uint,
    last-maintenance: uint,
    next-maintenance: uint,
    operating-hours: uint,
    registered-at: uint
  }
)

;; IoT Sensor Data
(define-map sensor-readings
  { equipment-id: uint, timestamp: uint }
  {
    temperature: uint,
    vibration: uint,
    pressure: uint,
    status-code: uint,
    alert-triggered: bool
  }
)

;; Work Orders
(define-map work-orders
  { work-order-id: uint }
  {
    equipment-id: uint,
    description: (string-ascii 500),
    priority: uint,
    status: uint,
    scheduled-date: uint,
    assigned-technician: (optional principal),
    created-at: uint,
    completed-at: (optional uint),
    cost: uint
  }
)

;; Parts Orders
(define-map parts-orders
  { parts-order-id: uint }
  {
    work-order-id: uint,
    equipment-id: uint,
    parts-list: (string-ascii 500),
    supplier: principal,
    total-cost: uint,
    status: uint,
    ordered-at: uint,
    delivered-at: (optional uint)
  }
)

;; Maintenance Records
(define-map maintenance-records
  { record-id: uint }
  {
    work-order-id: uint,
    equipment-id: uint,
    technician: principal,
    work-performed: (string-ascii 500),
    parts-used: (string-ascii 500),
    completion-notes: (string-ascii 500),
    verified: bool,
    completed-at: uint
  }
)

;; Technicians
(define-map technicians
  { technician: principal }
  {
    name: (string-ascii 100),
    specialization: (string-ascii 100),
    active-jobs: uint,
    completed-jobs: uint,
    rating: uint
  }
)

;; Read-only functions

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-sensor-reading (equipment-id uint) (timestamp uint))
  (map-get? sensor-readings { equipment-id: equipment-id, timestamp: timestamp })
)

(define-read-only (get-work-order (work-order-id uint))
  (map-get? work-orders { work-order-id: work-order-id })
)

(define-read-only (get-parts-order (parts-order-id uint))
  (map-get? parts-orders { parts-order-id: parts-order-id })
)

(define-read-only (get-maintenance-record (record-id uint))
  (map-get? maintenance-records { record-id: record-id })
)

(define-read-only (get-technician (technician principal))
  (map-get? technicians { technician: technician })
)

;; Public functions

;; Register equipment
(define-public (register-equipment
    (name (string-ascii 100))
    (model (string-ascii 100))
    (location (string-ascii 100))
    (maintenance-interval uint)
  )
  (let
    (
      (new-equipment-id (+ (var-get equipment-nonce) u1))
    )
    (asserts! (> maintenance-interval u0) err-invalid-input)
    
    (map-set equipment
      { equipment-id: new-equipment-id }
      {
        owner: tx-sender,
        name: name,
        model: model,
        location: location,
        status: status-operational,
        last-maintenance: block-height,
        next-maintenance: (+ block-height maintenance-interval),
        operating-hours: u0,
        registered-at: block-height
      }
    )
    
    (var-set equipment-nonce new-equipment-id)
    (ok new-equipment-id)
  )
)

;; Submit IoT sensor reading
(define-public (submit-sensor-reading
    (equipment-id uint)
    (temperature uint)
    (vibration uint)
    (pressure uint)
    (status-code uint)
  )
  (let
    (
      (equip (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
      (alert (or (> temperature u100) (> vibration u50) (> pressure u200)))
    )
    (map-set sensor-readings
      { equipment-id: equipment-id, timestamp: block-height }
      {
        temperature: temperature,
        vibration: vibration,
        pressure: pressure,
        status-code: status-code,
        alert-triggered: alert
      }
    )
    
    ;; Auto-trigger high priority work order if alert
    (if alert
      (begin
        (try! (create-work-order 
          equipment-id 
          "Alert triggered - immediate inspection required" 
          priority-high))
        (ok true)
      )
      (ok true)
    )
  )
)

;; Create work order
(define-public (create-work-order
    (equipment-id uint)
    (description (string-ascii 500))
    (priority uint)
  )
  (let
    (
      (equip (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
      (new-work-order-id (+ (var-get work-order-nonce) u1))
    )
    (asserts! (and (>= priority priority-low) (<= priority priority-critical)) err-invalid-input)
    
    (map-set work-orders
      { work-order-id: new-work-order-id }
      {
        equipment-id: equipment-id,
        description: description,
        priority: priority,
        status: work-pending,
        scheduled-date: u0,
        assigned-technician: none,
        created-at: block-height,
        completed-at: none,
        cost: u0
      }
    )
    
    ;; Update equipment status
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equip { status: status-maintenance-due })
    )
    
    (var-set work-order-nonce new-work-order-id)
    (ok new-work-order-id)
  )
)

;; Schedule work order
(define-public (schedule-work-order
    (work-order-id uint)
    (scheduled-date uint)
    (technician principal)
  )
  (let
    (
      (work-order (unwrap! (map-get? work-orders { work-order-id: work-order-id }) err-not-found))
      (equip (unwrap! (map-get? equipment { equipment-id: (get equipment-id work-order) }) err-not-found))
      (tech (unwrap! (map-get? technicians { technician: technician }) err-not-found))
    )
    (asserts! (is-eq (get status work-order) work-pending) err-invalid-status)
    (asserts! (> scheduled-date block-height) err-invalid-input)
    
    ;; Update work order
    (map-set work-orders
      { work-order-id: work-order-id }
      (merge work-order {
        status: work-scheduled,
        scheduled-date: scheduled-date,
        assigned-technician: (some technician)
      })
    )
    
    ;; Update equipment status
    (map-set equipment
      { equipment-id: (get equipment-id work-order) }
      (merge equip { status: status-maintenance-scheduled })
    )
    
    ;; Update technician active jobs
    (map-set technicians
      { technician: technician }
      (merge tech { active-jobs: (+ (get active-jobs tech) u1) })
    )
    
    (ok true)
  )
)

;; Order spare parts
(define-public (order-parts
    (work-order-id uint)
    (parts-list (string-ascii 500))
    (supplier principal)
    (total-cost uint)
  )
  (let
    (
      (work-order (unwrap! (map-get? work-orders { work-order-id: work-order-id }) err-not-found))
      (new-parts-order-id (+ (var-get parts-order-nonce) u1))
    )
    (asserts! (> total-cost u0) err-invalid-input)
    
    (map-set parts-orders
      { parts-order-id: new-parts-order-id }
      {
        work-order-id: work-order-id,
        equipment-id: (get equipment-id work-order),
        parts-list: parts-list,
        supplier: supplier,
        total-cost: total-cost,
        status: work-pending,
        ordered-at: block-height,
        delivered-at: none
      }
    )
    
    (var-set parts-order-nonce new-parts-order-id)
    (ok new-parts-order-id)
  )
)

;; Confirm parts delivery
(define-public (confirm-parts-delivery (parts-order-id uint))
  (let
    (
      (parts-order (unwrap! (map-get? parts-orders { parts-order-id: parts-order-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get supplier parts-order)) err-unauthorized)
    
    (map-set parts-orders
      { parts-order-id: parts-order-id }
      (merge parts-order {
        status: work-completed,
        delivered-at: (some block-height)
      })
    )
    
    (ok true)
  )
)

;; Start maintenance work
(define-public (start-maintenance (work-order-id uint))
  (let
    (
      (work-order (unwrap! (map-get? work-orders { work-order-id: work-order-id }) err-not-found))
      (equip (unwrap! (map-get? equipment { equipment-id: (get equipment-id work-order) }) err-not-found))
      (assigned-tech (unwrap! (get assigned-technician work-order) err-not-found))
    )
    (asserts! (is-eq tx-sender assigned-tech) err-unauthorized)
    (asserts! (is-eq (get status work-order) work-scheduled) err-invalid-status)
    
    (map-set work-orders
      { work-order-id: work-order-id }
      (merge work-order { status: work-in-progress })
    )
    
    (map-set equipment
      { equipment-id: (get equipment-id work-order) }
      (merge equip { status: status-under-maintenance })
    )
    
    (ok true)
  )
)

;; Complete maintenance work
(define-public (complete-maintenance
    (work-order-id uint)
    (work-performed (string-ascii 500))
    (parts-used (string-ascii 500))
    (completion-notes (string-ascii 500))
    (cost uint)
  )
  (let
    (
      (work-order (unwrap! (map-get? work-orders { work-order-id: work-order-id }) err-not-found))
      (equip (unwrap! (map-get? equipment { equipment-id: (get equipment-id work-order) }) err-not-found))
      (assigned-tech (unwrap! (get assigned-technician work-order) err-not-found))
      (tech (unwrap! (map-get? technicians { technician: assigned-tech }) err-not-found))
      (new-record-id (+ (var-get maintenance-record-nonce) u1))
    )
    (asserts! (is-eq tx-sender assigned-tech) err-unauthorized)
    (asserts! (is-eq (get status work-order) work-in-progress) err-invalid-status)
    
    ;; Create maintenance record
    (map-set maintenance-records
      { record-id: new-record-id }
      {
        work-order-id: work-order-id,
        equipment-id: (get equipment-id work-order),
        technician: tx-sender,
        work-performed: work-performed,
        parts-used: parts-used,
        completion-notes: completion-notes,
        verified: false,
        completed-at: block-height
      }
    )
    
    ;; Update work order
    (map-set work-orders
      { work-order-id: work-order-id }
      (merge work-order {
        status: work-completed,
        completed-at: (some block-height),
        cost: cost
      })
    )
    
    ;; Update equipment
    (map-set equipment
      { equipment-id: (get equipment-id work-order) }
      (merge equip {
        status: status-operational,
        last-maintenance: block-height,
        next-maintenance: (+ block-height u1000)
      })
    )
    
    ;; Update technician stats
    (map-set technicians
      { technician: assigned-tech }
      (merge tech {
        active-jobs: (- (get active-jobs tech) u1),
        completed-jobs: (+ (get completed-jobs tech) u1)
      })
    )
    
    (var-set maintenance-record-nonce new-record-id)
    (ok new-record-id)
  )
)

;; Verify maintenance work
(define-public (verify-maintenance (record-id uint))
  (let
    (
      (record (unwrap! (map-get? maintenance-records { record-id: record-id }) err-not-found))
      (equip (unwrap! (map-get? equipment { equipment-id: (get equipment-id record) }) err-not-found))
      (work-order (unwrap! (map-get? work-orders { work-order-id: (get work-order-id record) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner equip)) err-unauthorized)
    (asserts! (not (get verified record)) err-invalid-status)
    
    (map-set maintenance-records
      { record-id: record-id }
      (merge record { verified: true })
    )
    
    (map-set work-orders
      { work-order-id: (get work-order-id record) }
      (merge work-order { status: work-verified })
    )
    
    (ok true)
  )
)

;; Register technician
(define-public (register-technician
    (name (string-ascii 100))
    (specialization (string-ascii 100))
  )
  (begin
    (asserts! (is-none (map-get? technicians { technician: tx-sender })) err-invalid-input)
    
    (map-set technicians
      { technician: tx-sender }
      {
        name: name,
        specialization: specialization,
        active-jobs: u0,
        completed-jobs: u0,
        rating: u0
      }
    )
    
    (ok true)
  )
)

;; Update equipment operating hours
(define-public (update-operating-hours (equipment-id uint) (hours uint))
  (let
    (
      (equip (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner equip)) err-unauthorized)
    
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equip { operating-hours: hours })
    )
    
    (ok true)
  )
)


;; title: maintenance-scheduler-coordinator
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

