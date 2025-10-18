;; Equipment Sharing Coordinator
;; Coordinate agricultural equipment sharing among farmers,
;; manage equipment schedules, track usage patterns,
;; coordinate maintenance, and optimize equipment utilization

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_EQUIPMENT_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_EQUIPMENT_UNAVAILABLE (err u104))
(define-constant ERR_BOOKING_NOT_FOUND (err u105))
(define-constant ERR_INVALID_TIME (err u106))
(define-constant ERR_MAINTENANCE_REQUIRED (err u107))

;; Data Variables
(define-data-var next-equipment-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var platform-utilization-rate uint u0) ;; Overall platform utilization percentage
(define-data-var total-equipment-registered uint u0)

;; Data Maps
(define-map equipment-registry
  { equipment-id: uint }
  {
    equipment-name: (string-ascii 100),
    equipment-type: (string-ascii 50),
    owner: principal,
    hourly-rate: uint,
    maintenance-cost: uint,
    status: (string-ascii 20),
    location: (string-ascii 100),
    specifications: (string-ascii 200),
    total-usage-hours: uint,
    last-maintenance-date: uint
  }
)

(define-map equipment-bookings
  { booking-id: uint }
  {
    equipment-id: uint,
    farmer: principal,
    start-time: uint,
    end-time: uint,
    actual-usage-hours: uint,
    total-cost: uint,
    status: (string-ascii 20),
    booking-date: uint
  }
)

(define-map farmer-profiles
  { farmer: principal }
  {
    name: (string-ascii 100),
    farm-location: (string-ascii 100),
    total-bookings: uint,
    total-usage-hours: uint,
    reliability-score: uint,
    average-rating: uint,
    active-bookings: uint
  }
)

(define-map equipment-maintenance
  { equipment-id: uint }
  {
    next-maintenance-date: uint,
    maintenance-type: (string-ascii 50),
    estimated-cost: uint,
    maintenance-history: uint,
    requires-immediate-attention: bool
  }
)

(define-map usage-analytics
  { equipment-id: uint }
  {
    daily-usage-average: uint,
    peak-usage-periods: (string-ascii 100),
    seasonal-demand: uint,
    utilization-rate: uint,
    revenue-generated: uint
  }
)

(define-map equipment-availability
  { equipment-id: uint, date: uint }
  {
    available-hours: uint,
    booked-hours: uint,
    maintenance-hours: uint
  }
)

;; Read-only functions
(define-read-only (get-equipment-info (equipment-id uint))
  (map-get? equipment-registry { equipment-id: equipment-id })
)

(define-read-only (get-booking-info (booking-id uint))
  (map-get? equipment-bookings { booking-id: booking-id })
)

(define-read-only (get-farmer-profile (farmer principal))
  (map-get? farmer-profiles { farmer: farmer })
)

(define-read-only (get-equipment-maintenance (equipment-id uint))
  (map-get? equipment-maintenance { equipment-id: equipment-id })
)

(define-read-only (get-usage-analytics (equipment-id uint))
  (map-get? usage-analytics { equipment-id: equipment-id })
)

(define-read-only (get-equipment-availability (equipment-id uint) (date uint))
  (map-get? equipment-availability { equipment-id: equipment-id, date: date })
)

(define-read-only (get-platform-stats)
  {
    total-equipment: (var-get total-equipment-registered),
    next-equipment-id: (var-get next-equipment-id),
    next-booking-id: (var-get next-booking-id),
    platform-utilization: (var-get platform-utilization-rate)
  }
)

;; Public functions
(define-public (register-equipment
    (equipment-name (string-ascii 100))
    (equipment-type (string-ascii 50))
    (hourly-rate uint)
    (maintenance-cost uint)
    (location (string-ascii 100))
    (specifications (string-ascii 200))
  )
  (let
    (
      (equipment-id (var-get next-equipment-id))
      (current-block block-height)
    )
    (asserts! (> hourly-rate u0) ERR_INVALID_AMOUNT)
    
    ;; Register new equipment
    (map-set equipment-registry
      { equipment-id: equipment-id }
      {
        equipment-name: equipment-name,
        equipment-type: equipment-type,
        owner: tx-sender,
        hourly-rate: hourly-rate,
        maintenance-cost: maintenance-cost,
        status: "available",
        location: location,
        specifications: specifications,
        total-usage-hours: u0,
        last-maintenance-date: current-block
      }
    )
    
    ;; Initialize maintenance schedule
    (map-set equipment-maintenance
      { equipment-id: equipment-id }
      {
        next-maintenance-date: (+ current-block u1440), ;; ~10 days
        maintenance-type: "routine",
        estimated-cost: maintenance-cost,
        maintenance-history: u0,
        requires-immediate-attention: false
      }
    )
    
    ;; Initialize usage analytics
    (map-set usage-analytics
      { equipment-id: equipment-id }
      {
        daily-usage-average: u0,
        peak-usage-periods: "",
        seasonal-demand: u50,
        utilization-rate: u0,
        revenue-generated: u0
      }
    )
    
    ;; Update counters
    (var-set next-equipment-id (+ equipment-id u1))
    (var-set total-equipment-registered (+ (var-get total-equipment-registered) u1))
    
    (ok equipment-id)
  )
)

(define-public (book-equipment
    (equipment-id uint)
    (start-time uint)
    (end-time uint)
  )
  (let
    (
      (equipment-info (unwrap! (get-equipment-info equipment-id) ERR_EQUIPMENT_NOT_FOUND))
      (booking-id (var-get next-booking-id))
      (usage-hours (- end-time start-time))
      (total-cost (* usage-hours (get hourly-rate equipment-info)))
    )
    (asserts! (> end-time start-time) ERR_INVALID_TIME)
    (asserts! (is-eq (get status equipment-info) "available") ERR_EQUIPMENT_UNAVAILABLE)
    
    ;; Create booking record
    (map-set equipment-bookings
      { booking-id: booking-id }
      {
        equipment-id: equipment-id,
        farmer: tx-sender,
        start-time: start-time,
        end-time: end-time,
        actual-usage-hours: u0,
        total-cost: total-cost,
        status: "confirmed",
        booking-date: block-height
      }
    )
    
    ;; Update equipment status
    (map-set equipment-registry
      { equipment-id: equipment-id }
      (merge equipment-info { status: "booked" })
    )
    
    ;; Update farmer profile
    (update-farmer-profile tx-sender usage-hours)
    
    ;; Update counters
    (var-set next-booking-id (+ booking-id u1))
    
    (ok booking-id)
  )
)

(define-public (complete-usage
    (booking-id uint)
    (actual-usage-hours uint)
  )
  (let
    (
      (booking-info (unwrap! (get-booking-info booking-id) ERR_BOOKING_NOT_FOUND))
      (equipment-info (unwrap! (get-equipment-info (get equipment-id booking-info)) ERR_EQUIPMENT_NOT_FOUND))
      (actual-cost (* actual-usage-hours (get hourly-rate equipment-info)))
    )
    (asserts! (is-eq (get farmer booking-info) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status booking-info) "confirmed") ERR_BOOKING_NOT_FOUND)
    (asserts! (> actual-usage-hours u0) ERR_INVALID_AMOUNT)
    
    ;; Update booking with actual usage
    (map-set equipment-bookings
      { booking-id: booking-id }
      (merge booking-info
        {
          actual-usage-hours: actual-usage-hours,
          total-cost: actual-cost,
          status: "completed"
        }
      )
    )
    
    ;; Update equipment usage statistics
    (map-set equipment-registry
      { equipment-id: (get equipment-id booking-info) }
      (merge equipment-info
        {
          total-usage-hours: (+ (get total-usage-hours equipment-info) actual-usage-hours),
          status: "available"
        }
      )
    )
    
    ;; Update usage analytics
    (update-usage-analytics (get equipment-id booking-info) actual-usage-hours actual-cost)
    
    ;; Check if maintenance is needed
    (check-maintenance-requirements (get equipment-id booking-info))
    
    (ok actual-cost)
  )
)

(define-public (schedule-maintenance
    (equipment-id uint)
    (maintenance-type (string-ascii 50))
    (scheduled-date uint)
    (estimated-cost uint)
  )
  (let
    (
      (equipment-info (unwrap! (get-equipment-info equipment-id) ERR_EQUIPMENT_NOT_FOUND))
    )
    (asserts! (is-eq (get owner equipment-info) tx-sender) ERR_UNAUTHORIZED)
    
    ;; Schedule maintenance
    (map-set equipment-maintenance
      { equipment-id: equipment-id }
      {
        next-maintenance-date: scheduled-date,
        maintenance-type: maintenance-type,
        estimated-cost: estimated-cost,
        maintenance-history: (+ (default-to u0 (get maintenance-history (get-equipment-maintenance equipment-id))) u1),
        requires-immediate-attention: false
      }
    )
    
    ;; Update equipment status if maintenance is due soon
    (if (<= scheduled-date (+ block-height u144)) ;; Within 1 day
        (map-set equipment-registry
          { equipment-id: equipment-id }
          (merge equipment-info { status: "maintenance" })
        )
        true
    )
    
    (ok true)
  )
)

(define-public (complete-maintenance
    (equipment-id uint)
    (actual-cost uint)
  )
  (let
    (
      (equipment-info (unwrap! (get-equipment-info equipment-id) ERR_EQUIPMENT_NOT_FOUND))
    )
    (asserts! (is-eq (get owner equipment-info) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status equipment-info) "maintenance") ERR_EQUIPMENT_UNAVAILABLE)
    
    ;; Update equipment after maintenance
    (map-set equipment-registry
      { equipment-id: equipment-id }
      (merge equipment-info
        {
          status: "available",
          last-maintenance-date: block-height
        }
      )
    )
    
    ;; Reset maintenance schedule
    (map-set equipment-maintenance
      { equipment-id: equipment-id }
      {
        next-maintenance-date: (+ block-height u4320), ;; ~30 days
        maintenance-type: "routine",
        estimated-cost: (get maintenance-cost equipment-info),
        maintenance-history: (+ (default-to u0 (get maintenance-history (get-equipment-maintenance equipment-id))) u1),
        requires-immediate-attention: false
      }
    )
    
    (ok true)
  )
)

;; Private functions
(define-private (update-farmer-profile (farmer principal) (usage-hours uint))
  (let
    (
      (current-profile (default-to
        {
          name: "",
          farm-location: "",
          total-bookings: u0,
          total-usage-hours: u0,
          reliability-score: u50,
          average-rating: u0,
          active-bookings: u0
        }
        (get-farmer-profile farmer)
      ))
    )
    (map-set farmer-profiles
      { farmer: farmer }
      (merge current-profile
        {
          total-bookings: (+ (get total-bookings current-profile) u1),
          total-usage-hours: (+ (get total-usage-hours current-profile) usage-hours)
        }
      )
    )
  )
)

(define-private (update-usage-analytics (equipment-id uint) (usage-hours uint) (revenue uint))
  (let
    (
      (current-analytics (default-to
        {
          daily-usage-average: u0,
          peak-usage-periods: "",
          seasonal-demand: u50,
          utilization-rate: u0,
          revenue-generated: u0
        }
        (get-usage-analytics equipment-id)
      ))
    )
    (map-set usage-analytics
      { equipment-id: equipment-id }
      (merge current-analytics
        {
          revenue-generated: (+ (get revenue-generated current-analytics) revenue),
          utilization-rate: (calculate-utilization-rate equipment-id usage-hours)
        }
      )
    )
  )
)

(define-private (calculate-utilization-rate (equipment-id uint) (new-usage-hours uint))
  (let
    (
      (equipment-info (default-to
        {
          equipment-name: "",
          equipment-type: "",
          owner: tx-sender,
          hourly-rate: u0,
          maintenance-cost: u0,
          status: "",
          location: "",
          specifications: "",
          total-usage-hours: u0,
          last-maintenance-date: u0
        }
        (get-equipment-info equipment-id)
      ))
      (total-hours (+ (get total-usage-hours equipment-info) new-usage-hours))
      (available-hours u8760) ;; Hours in a year
    )
    (if (> available-hours u0)
        (/ (* total-hours u100) available-hours)
        u0
    )
  )
)

(define-private (check-maintenance-requirements (equipment-id uint))
  (let
    (
      (equipment-info (unwrap-panic (get-equipment-info equipment-id)))
      (maintenance-info (unwrap-panic (get-equipment-maintenance equipment-id)))
    )
    ;; Check if maintenance is overdue based on usage hours
    (if (>= (get total-usage-hours equipment-info) u500) ;; 500 hours threshold
        (map-set equipment-maintenance
          { equipment-id: equipment-id }
          (merge maintenance-info { requires-immediate-attention: true })
        )
        true
    )
  )
)


;; title: equipment-sharing-coordinator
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

