;; Cost Sharing Optimizer
;; Optimize equipment cost-sharing arrangements and pricing,
;; calculate fair usage fees, manage payment distribution,
;; track operational costs, and ensure equitable cost allocation

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_EQUIPMENT_NOT_FOUND (err u201))
(define-constant ERR_INVALID_AMOUNT (err u202))
(define-constant ERR_PAYMENT_NOT_FOUND (err u203))
(define-constant ERR_INSUFFICIENT_BALANCE (err u204))
(define-constant ERR_ALREADY_PAID (err u205))
(define-constant ERR_INVALID_PERCENTAGE (err u206))

;; Data Variables
(define-data-var next-cost-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% platform fee
(define-data-var total-revenue-processed uint u0)
(define-data-var maintenance-reserve-fund uint u0)

;; Data Maps
(define-map cost-structures
  { equipment-id: uint }
  {
    base-hourly-rate: uint,
    maintenance-rate: uint,
    fuel-cost-per-hour: uint,
    depreciation-rate: uint,
    insurance-cost: uint,
    operator-fee: uint,
    total-operational-cost: uint
  }
)

(define-map payment-records
  { payment-id: uint }
  {
    equipment-id: uint,
    farmer: principal,
    owner: principal,
    usage-hours: uint,
    base-cost: uint,
    maintenance-share: uint,
    fuel-cost: uint,
    platform-fee: uint,
    total-amount: uint,
    payment-date: uint,
    status: (string-ascii 20)
  }
)

(define-map cost-sharing-groups
  { group-id: uint }
  {
    equipment-ids: (list 10 uint),
    participants: (list 20 principal),
    total-shared-costs: uint,
    cost-per-participant: uint,
    maintenance-fund: uint,
    active: bool
  }
)

(define-map farmer-balances
  { farmer: principal }
  {
    available-balance: uint,
    pending-payments: uint,
    total-paid: uint,
    maintenance-contributions: uint,
    earned-credits: uint
  }
)

(define-map equipment-financials
  { equipment-id: uint }
  {
    total-revenue: uint,
    maintenance-costs: uint,
    operational-costs: uint,
    profit-margin: uint,
    cost-per-hour: uint,
    utilization-efficiency: uint
  }
)

(define-map usage-billing
  { billing-id: uint }
  {
    equipment-id: uint,
    farmer: principal,
    usage-date: uint,
    hours-used: uint,
    calculated-cost: uint,
    discounts-applied: uint,
    final-amount: uint,
    billing-status: (string-ascii 20)
  }
)

;; Read-only functions
(define-read-only (get-cost-structure (equipment-id uint))
  (map-get? cost-structures { equipment-id: equipment-id })
)

(define-read-only (get-payment-record (payment-id uint))
  (map-get? payment-records { payment-id: payment-id })
)

(define-read-only (get-cost-sharing-group (group-id uint))
  (map-get? cost-sharing-groups { group-id: group-id })
)

(define-read-only (get-farmer-balance (farmer principal))
  (map-get? farmer-balances { farmer: farmer })
)

(define-read-only (get-equipment-financials (equipment-id uint))
  (map-get? equipment-financials { equipment-id: equipment-id })
)

(define-read-only (get-usage-billing (billing-id uint))
  (map-get? usage-billing { billing-id: billing-id })
)

(define-read-only (get-platform-stats)
  {
    next-cost-id: (var-get next-cost-id),
    platform-fee-rate: (var-get platform-fee-rate),
    total-revenue: (var-get total-revenue-processed),
    maintenance-fund: (var-get maintenance-reserve-fund)
  }
)

(define-read-only (calculate-fair-usage-cost
    (equipment-id uint)
    (usage-hours uint)
    (fuel-consumed uint)
  )
  (let
    (
      (cost-structure (unwrap-panic (get-cost-structure equipment-id)))
      (base-cost (* usage-hours (get base-hourly-rate cost-structure)))
      (maintenance-cost (* usage-hours (get maintenance-rate cost-structure)))
      (fuel-cost (* fuel-consumed (get fuel-cost-per-hour cost-structure)))
      (depreciation (* usage-hours (get depreciation-rate cost-structure)))
      (insurance-portion (/ (get insurance-cost cost-structure) u8760)) ;; Annual insurance / hours per year
      (total-before-fees (+ (+ (+ base-cost maintenance-cost) fuel-cost) (+ depreciation insurance-portion)))
      (platform-fee (/ (* total-before-fees (var-get platform-fee-rate)) u10000))
    )
    {
      base-cost: base-cost,
      maintenance-cost: maintenance-cost,
      fuel-cost: fuel-cost,
      depreciation: depreciation,
      insurance-portion: insurance-portion,
      platform-fee: platform-fee,
      total-cost: (+ total-before-fees platform-fee)
    }
  )
)

;; Public functions
(define-public (set-cost-structure
    (equipment-id uint)
    (base-hourly-rate uint)
    (maintenance-rate uint)
    (fuel-cost-per-hour uint)
    (depreciation-rate uint)
    (insurance-cost uint)
    (operator-fee uint)
  )
  (let
    (
      (total-cost (+ (+ (+ base-hourly-rate maintenance-rate) fuel-cost-per-hour)
                     (+ (+ depreciation-rate insurance-cost) operator-fee)))
    )
    (asserts! (> base-hourly-rate u0) ERR_INVALID_AMOUNT)
    
    ;; Set cost structure for equipment
    (map-set cost-structures
      { equipment-id: equipment-id }
      {
        base-hourly-rate: base-hourly-rate,
        maintenance-rate: maintenance-rate,
        fuel-cost-per-hour: fuel-cost-per-hour,
        depreciation-rate: depreciation-rate,
        insurance-cost: insurance-cost,
        operator-fee: operator-fee,
        total-operational-cost: total-cost
      }
    )
    
    ;; Initialize equipment financials
    (map-set equipment-financials
      { equipment-id: equipment-id }
      {
        total-revenue: u0,
        maintenance-costs: u0,
        operational-costs: u0,
        profit-margin: u0,
        cost-per-hour: total-cost,
        utilization-efficiency: u0
      }
    )
    
    (ok equipment-id)
  )
)

(define-public (process-usage-payment
    (equipment-id uint)
    (farmer principal)
    (owner principal)
    (usage-hours uint)
    (fuel-consumed uint)
  )
  (let
    (
      (payment-id (var-get next-cost-id))
      (cost-calculation (calculate-fair-usage-cost equipment-id usage-hours fuel-consumed))
      (total-amount (get total-cost cost-calculation))
      (maintenance-share (get maintenance-cost cost-calculation))
      (platform-fee (get platform-fee cost-calculation))
    )
    (asserts! (> usage-hours u0) ERR_INVALID_AMOUNT)
    
    ;; Create payment record
    (map-set payment-records
      { payment-id: payment-id }
      {
        equipment-id: equipment-id,
        farmer: farmer,
        owner: owner,
        usage-hours: usage-hours,
        base-cost: (get base-cost cost-calculation),
        maintenance-share: maintenance-share,
        fuel-cost: (get fuel-cost cost-calculation),
        platform-fee: platform-fee,
        total-amount: total-amount,
        payment-date: block-height,
        status: "pending"
      }
    )
    
    ;; Update farmer balance
    (update-farmer-balance farmer total-amount maintenance-share)
    
    ;; Update equipment financials
    (update-equipment-financials equipment-id total-amount maintenance-share)
    
    ;; Add to maintenance reserve fund
    (var-set maintenance-reserve-fund (+ (var-get maintenance-reserve-fund) maintenance-share))
    
    ;; Update platform revenue
    (var-set total-revenue-processed (+ (var-get total-revenue-processed) total-amount))
    
    ;; Update counter
    (var-set next-cost-id (+ payment-id u1))
    
    (ok payment-id)
  )
)

(define-public (create-cost-sharing-group
    (equipment-ids (list 10 uint))
    (participants (list 20 principal))
  )
  (let
    (
      (group-id (var-get next-cost-id))
      (participant-count (len participants))
    )
    (asserts! (> participant-count u0) ERR_INVALID_AMOUNT)
    
    ;; Create cost-sharing group
    (map-set cost-sharing-groups
      { group-id: group-id }
      {
        equipment-ids: equipment-ids,
        participants: participants,
        total-shared-costs: u0,
        cost-per-participant: u0,
        maintenance-fund: u0,
        active: true
      }
    )
    
    ;; Update counter
    (var-set next-cost-id (+ group-id u1))
    
    (ok group-id)
  )
)

(define-public (distribute-group-costs
    (group-id uint)
    (total-costs uint)
  )
  (let
    (
      (group-info (unwrap! (get-cost-sharing-group group-id) ERR_EQUIPMENT_NOT_FOUND))
      (participant-count (len (get participants group-info)))
      (cost-per-participant (/ total-costs participant-count))
    )
    (asserts! (> total-costs u0) ERR_INVALID_AMOUNT)
    (asserts! (get active group-info) ERR_UNAUTHORIZED)
    
    ;; Update group with distributed costs
    (map-set cost-sharing-groups
      { group-id: group-id }
      (merge group-info
        {
          total-shared-costs: total-costs,
          cost-per-participant: cost-per-participant,
          maintenance-fund: (/ total-costs u10) ;; 10% to maintenance fund
        }
      )
    )
    
    ;; Distribute costs among participants
    (distribute-costs-to-participants (get participants group-info) cost-per-participant)
    
    (ok cost-per-participant)
  )
)

(define-public (apply-usage-discount
    (farmer principal)
    (discount-percentage uint)
    (equipment-id uint)
  )
  (let
    (
      (farmer-balance (default-to
        {
          available-balance: u0,
          pending-payments: u0,
          total-paid: u0,
          maintenance-contributions: u0,
          earned-credits: u0
        }
        (get-farmer-balance farmer)
      ))
    )
    (asserts! (<= discount-percentage u5000) ERR_INVALID_PERCENTAGE) ;; Max 50% discount
    (asserts! (>= (get total-paid farmer-balance) u10000) ERR_UNAUTHORIZED) ;; Minimum usage requirement
    
    ;; Apply discount by adding credits
    (let
      (
        (discount-amount (/ (* (get total-paid farmer-balance) discount-percentage) u10000))
      )
      (map-set farmer-balances
        { farmer: farmer }
        (merge farmer-balance
          {
            earned-credits: (+ (get earned-credits farmer-balance) discount-amount)
          }
        )
      )
      
      (ok discount-amount)
    )
  )
)

(define-public (process-maintenance-payment
    (equipment-id uint)
    (maintenance-cost uint)
  )
  (let
    (
      (current-equipment-financials (default-to
        {
          total-revenue: u0,
          maintenance-costs: u0,
          operational-costs: u0,
          profit-margin: u0,
          cost-per-hour: u0,
          utilization-efficiency: u0
        }
        (get-equipment-financials equipment-id)
      ))
    )
    (asserts! (> maintenance-cost u0) ERR_INVALID_AMOUNT)
    (asserts! (>= (var-get maintenance-reserve-fund) maintenance-cost) ERR_INSUFFICIENT_BALANCE)
    
    ;; Deduct from maintenance reserve
    (var-set maintenance-reserve-fund (- (var-get maintenance-reserve-fund) maintenance-cost))
    
    ;; Update equipment maintenance costs
    (map-set equipment-financials
      { equipment-id: equipment-id }
      (merge current-equipment-financials
        {
          maintenance-costs: (+ (get maintenance-costs current-equipment-financials) maintenance-cost),
          operational-costs: (+ (get operational-costs current-equipment-financials) maintenance-cost)
        }
      )
    )
    
    (ok maintenance-cost)
  )
)

(define-public (calculate-profit-sharing
    (equipment-id uint)
    (revenue-period uint)
  )
  (let
    (
      (financials (unwrap! (get-equipment-financials equipment-id) ERR_EQUIPMENT_NOT_FOUND))
      (revenue (get total-revenue financials))
      (costs (get operational-costs financials))
      (profit (if (> revenue costs) (- revenue costs) u0))
      (profit-margin (if (> revenue u0) (/ (* profit u100) revenue) u0))
    )
    ;; Update profit margin
    (map-set equipment-financials
      { equipment-id: equipment-id }
      (merge financials { profit-margin: profit-margin })
    )
    
    (ok {
      revenue: revenue,
      costs: costs,
      profit: profit,
      profit-margin: profit-margin
    })
  )
)

;; Private functions
(define-private (update-farmer-balance (farmer principal) (amount uint) (maintenance-share uint))
  (let
    (
      (current-balance (default-to
        {
          available-balance: u0,
          pending-payments: u0,
          total-paid: u0,
          maintenance-contributions: u0,
          earned-credits: u0
        }
        (get-farmer-balance farmer)
      ))
    )
    (map-set farmer-balances
      { farmer: farmer }
      (merge current-balance
        {
          pending-payments: (+ (get pending-payments current-balance) amount),
          total-paid: (+ (get total-paid current-balance) amount),
          maintenance-contributions: (+ (get maintenance-contributions current-balance) maintenance-share)
        }
      )
    )
  )
)

(define-private (update-equipment-financials (equipment-id uint) (revenue uint) (maintenance-cost uint))
  (let
    (
      (current-financials (default-to
        {
          total-revenue: u0,
          maintenance-costs: u0,
          operational-costs: u0,
          profit-margin: u0,
          cost-per-hour: u0,
          utilization-efficiency: u0
        }
        (get-equipment-financials equipment-id)
      ))
    )
    (map-set equipment-financials
      { equipment-id: equipment-id }
      (merge current-financials
        {
          total-revenue: (+ (get total-revenue current-financials) revenue),
          maintenance-costs: (+ (get maintenance-costs current-financials) maintenance-cost),
          operational-costs: (+ (get operational-costs current-financials) maintenance-cost)
        }
      )
    )
  )
)

(define-private (distribute-costs-to-participants (participants (list 20 principal)) (cost-per-participant uint))
  (fold distribute-cost-to-farmer participants cost-per-participant)
)

(define-private (distribute-cost-to-farmer (farmer principal) (cost uint))
  (let
    (
      (current-balance (default-to
        {
          available-balance: u0,
          pending-payments: u0,
          total-paid: u0,
          maintenance-contributions: u0,
          earned-credits: u0
        }
        (get-farmer-balance farmer)
      ))
    )
    (map-set farmer-balances
      { farmer: farmer }
      (merge current-balance
        {
          pending-payments: (+ (get pending-payments current-balance) cost)
        }
      )
    )
    cost ;; Return cost for fold continuation
  )
)


;; title: cost-sharing-optimizer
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

