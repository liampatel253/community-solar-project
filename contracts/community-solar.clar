
;; title: community-solar
;; version: 1.0.0
;; summary: Community Solar Project Management Platform
;; description: Smart contract for managing shared renewable energy subscriptions, credit allocation, and maintenance coordination

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_INSUFFICIENT_BALANCE (err u102))
(define-constant ERR_PROJECT_NOT_FOUND (err u103))
(define-constant ERR_SUBSCRIPTION_NOT_FOUND (err u104))
(define-constant ERR_PROJECT_INACTIVE (err u105))
(define-constant ERR_ALREADY_SUBSCRIBED (err u106))
(define-constant ERR_INVALID_DURATION (err u107))

;; data vars
(define-data-var next-project-id uint u1)
(define-data-var next-subscription-id uint u1)
(define-data-var contract-balance uint u0)

;; data maps
(define-map solar-projects uint {
  name: (string-ascii 64),
  location: (string-ascii 128),
  capacity-kwh: uint,
  cost-per-kwh: uint,
  monthly-fee: uint,
  status: (string-ascii 16),
  owner: principal,
  created-at: uint
})

(define-map project-subscriptions uint {
  project-id: uint,
  subscriber: principal,
  kwh-allocation: uint,
  monthly-fee: uint,
  start-block: uint,
  duration-months: uint,
  status: (string-ascii 16),
  credits-earned: uint,
  payments-made: uint
})

(define-map user-subscriptions principal (list 20 uint))
(define-map project-subscribers uint (list 100 uint))
(define-map maintenance-records uint {
  project-id: uint,
  description: (string-ascii 256),
  cost: uint,
  performed-by: principal,
  timestamp: uint
})

;; public functions

;; Create a new solar project
(define-public (create-project (name (string-ascii 64)) (location (string-ascii 128)) (capacity-kwh uint) (cost-per-kwh uint) (monthly-fee uint))
  (let ((project-id (var-get next-project-id)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (> capacity-kwh u0) ERR_INVALID_AMOUNT)
    (asserts! (> cost-per-kwh u0) ERR_INVALID_AMOUNT)
    (asserts! (> monthly-fee u0) ERR_INVALID_AMOUNT)
    
    (map-set solar-projects project-id {
      name: name,
      location: location,
      capacity-kwh: capacity-kwh,
      cost-per-kwh: cost-per-kwh,
      monthly-fee: monthly-fee,
      status: "active",
      owner: tx-sender,
      created-at: stacks-block-height
    })
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Subscribe to a solar project
(define-public (subscribe-to-project (project-id uint) (kwh-allocation uint) (duration-months uint))
  (let (
    (project (unwrap! (map-get? solar-projects project-id) ERR_PROJECT_NOT_FOUND))
    (subscription-id (var-get next-subscription-id))
    (user-subs (default-to (list) (map-get? user-subscriptions tx-sender)))
    (project-subs (default-to (list) (map-get? project-subscribers project-id)))
  )
    (asserts! (is-eq (get status project) "active") ERR_PROJECT_INACTIVE)
    (asserts! (> kwh-allocation u0) ERR_INVALID_AMOUNT)
    (asserts! (and (>= duration-months u1) (<= duration-months u24)) ERR_INVALID_DURATION)
    (asserts! (is-none (index-of user-subs project-id)) ERR_ALREADY_SUBSCRIBED)
    
    (map-set project-subscriptions subscription-id {
      project-id: project-id,
      subscriber: tx-sender,
      kwh-allocation: kwh-allocation,
      monthly-fee: (get monthly-fee project),
      start-block: stacks-block-height,
      duration-months: duration-months,
      status: "active",
      credits-earned: u0,
      payments-made: u0
    })
    
    (map-set user-subscriptions tx-sender (unwrap! (as-max-len? (append user-subs subscription-id) u20) ERR_INVALID_AMOUNT))
    (map-set project-subscribers project-id (unwrap! (as-max-len? (append project-subs subscription-id) u100) ERR_INVALID_AMOUNT))
    
    (var-set next-subscription-id (+ subscription-id u1))
    (ok subscription-id)
  )
)

;; Make monthly payment for subscription
(define-public (make-payment (subscription-id uint))
  (let ((subscription (unwrap! (map-get? project-subscriptions subscription-id) ERR_SUBSCRIPTION_NOT_FOUND)))
    (asserts! (is-eq (get subscriber subscription) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status subscription) "active") ERR_PROJECT_INACTIVE)
    
    (try! (stx-transfer? (get monthly-fee subscription) tx-sender (get owner (unwrap! (map-get? solar-projects (get project-id subscription)) ERR_PROJECT_NOT_FOUND))))
    
    (map-set project-subscriptions subscription-id
      (merge subscription { payments-made: (+ (get payments-made subscription) u1) })
    )
    
    (var-set contract-balance (+ (var-get contract-balance) (get monthly-fee subscription)))
    (ok true)
  )
)

;; Allocate energy credits to subscribers
(define-public (allocate-credits (subscription-id uint) (credits uint))
  (let ((subscription (unwrap! (map-get? project-subscriptions subscription-id) ERR_SUBSCRIPTION_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (> credits u0) ERR_INVALID_AMOUNT)
    
    (map-set project-subscriptions subscription-id
      (merge subscription { credits-earned: (+ (get credits-earned subscription) credits) })
    )
    
    (ok true)
  )
)

;; Record maintenance activity
(define-public (record-maintenance (project-id uint) (description (string-ascii 256)) (cost uint))
  (let ((project (unwrap! (map-get? solar-projects project-id) ERR_PROJECT_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner project)) ERR_NOT_AUTHORIZED)
    (asserts! (>= cost u0) ERR_INVALID_AMOUNT)
    
    (map-set maintenance-records (var-get next-project-id) {
      project-id: project-id,
      description: description,
      cost: cost,
      performed-by: tx-sender,
      timestamp: stacks-block-height
    })
    
    (ok true)
  )
)

;; Cancel subscription
(define-public (cancel-subscription (subscription-id uint))
  (let ((subscription (unwrap! (map-get? project-subscriptions subscription-id) ERR_SUBSCRIPTION_NOT_FOUND)))
    (asserts! (is-eq (get subscriber subscription) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set project-subscriptions subscription-id
      (merge subscription { status: "cancelled" })
    )
    
    (ok true)
  )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status (string-ascii 16)))
  (let ((project (unwrap! (map-get? solar-projects project-id) ERR_PROJECT_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner project)) ERR_NOT_AUTHORIZED)
    
    (map-set solar-projects project-id
      (merge project { status: new-status })
    )
    
    (ok true)
  )
)

;; read only functions

;; Get project details
(define-read-only (get-project (project-id uint))
  (map-get? solar-projects project-id)
)

;; Get subscription details
(define-read-only (get-subscription (subscription-id uint))
  (map-get? project-subscriptions subscription-id)
)

;; Get user subscriptions
(define-read-only (get-user-subscriptions (user principal))
  (map-get? user-subscriptions user)
)

;; Get project subscribers
(define-read-only (get-project-subscribers (project-id uint))
  (map-get? project-subscribers project-id)
)

;; Get total credits earned by user
(define-read-only (get-user-total-credits (user principal))
  (let ((user-subs (default-to (list) (map-get? user-subscriptions user))))
    (fold calculate-user-credits user-subs u0)
  )
)

;; Get project capacity utilization
(define-read-only (get-project-utilization (project-id uint))
  (let (
    (project (unwrap! (map-get? solar-projects project-id) (err u0)))
    (subscribers (default-to (list) (map-get? project-subscribers project-id)))
  )
    (ok {
      capacity: (get capacity-kwh project),
      allocated: (fold calculate-allocated-capacity subscribers u0),
      utilization-percentage: (/ (* (fold calculate-allocated-capacity subscribers u0) u100) (get capacity-kwh project))
    })
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-projects: (- (var-get next-project-id) u1),
    total-subscriptions: (- (var-get next-subscription-id) u1),
    contract-balance: (var-get contract-balance)
  }
)

;; private functions

;; Calculate total credits for a user
(define-private (calculate-user-credits (subscription-id uint) (acc uint))
  (match (map-get? project-subscriptions subscription-id)
    subscription (+ acc (get credits-earned subscription))
    acc
  )
)

;; Calculate total allocated capacity for a project
(define-private (calculate-allocated-capacity (subscription-id uint) (acc uint))
  (match (map-get? project-subscriptions subscription-id)
    subscription (+ acc (get kwh-allocation subscription))
    acc
  )
)

