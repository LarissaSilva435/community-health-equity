;; title: health-equity-coordinator
;; version: 1.0.0
;; summary: Manages community health programs and healthcare equity initiatives
;; description: Coordinates health program development, provider networks, advocacy campaigns,
;;              resource distribution, and health disparity measurement

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))

;; data vars
(define-data-var program-nonce uint u0)
(define-data-var provider-nonce uint u0)
(define-data-var campaign-nonce uint u0)
(define-data-var resource-nonce uint u0)

;; data maps

;; Health programs
(define-map health-programs
  uint
  {
    program-name: (string-ascii 100),
    description: (string-utf8 400),
    coordinator: principal,
    target-population: (string-ascii 100),
    start-date: uint,
    participants: uint,
    resources-allocated: uint,
    active: bool
  }
)

;; Healthcare providers
(define-map healthcare-providers
  uint
  {
    provider-name: (string-ascii 100),
    specialty: (string-ascii 100),
    provider-address: principal,
    verified: bool,
    patients-served: uint,
    programs-joined: uint
  }
)

;; Advocacy campaigns
(define-map advocacy-campaigns
  uint
  {
    campaign-name: (string-ascii 100),
    focus-area: (string-ascii 100),
    organizer: principal,
    launch-date: uint,
    supporters: uint,
    goal-description: (string-utf8 300),
    status: (string-ascii 20)
  }
)

;; Resource distribution
(define-map resource-distributions
  uint
  {
    resource-type: (string-ascii 50),
    amount: uint,
    recipient-program: uint,
    distributor: principal,
    distribution-date: uint,
    approved: bool
  }
)

;; Health disparity metrics
(define-map disparity-metrics
  { program-id: uint, metric-type: (string-ascii 50) }
  { baseline-value: uint, current-value: uint, improvement-percent: uint, last-updated: uint }
)

;; Program participants
(define-map program-participants
  { program-id: uint, participant: principal }
  { enrolled-at: uint, active: bool, services-received: uint }
)

;; public functions

;; Create health program
(define-public (create-health-program
    (program-name (string-ascii 100))
    (description (string-utf8 400))
    (target-population (string-ascii 100)))
  (let
    (
      (program-id (var-get program-nonce))
      (coordinator tx-sender)
    )
    (map-set health-programs program-id {
      program-name: program-name,
      description: description,
      coordinator: coordinator,
      target-population: target-population,
      start-date: stacks-block-height,
      participants: u0,
      resources-allocated: u0,
      active: true
    })
    (var-set program-nonce (+ program-id u1))
    (ok program-id)
  )
)

;; Register healthcare provider
(define-public (register-healthcare-provider
    (provider-name (string-ascii 100))
    (specialty (string-ascii 100)))
  (let
    (
      (provider-id (var-get provider-nonce))
      (provider-address tx-sender)
    )
    (map-set healthcare-providers provider-id {
      provider-name: provider-name,
      specialty: specialty,
      provider-address: provider-address,
      verified: false,
      patients-served: u0,
      programs-joined: u0
    })
    (var-set provider-nonce (+ provider-id u1))
    (ok provider-id)
  )
)

;; Verify healthcare provider
(define-public (verify-provider (provider-id uint))
  (let
    (
      (provider (unwrap! (map-get? healthcare-providers provider-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (ok (map-set healthcare-providers provider-id
      (merge provider { verified: true })))
  )
)

;; Launch advocacy campaign
(define-public (launch-advocacy-campaign
    (campaign-name (string-ascii 100))
    (focus-area (string-ascii 100))
    (goal-description (string-utf8 300)))
  (let
    (
      (campaign-id (var-get campaign-nonce))
      (organizer tx-sender)
    )
    (map-set advocacy-campaigns campaign-id {
      campaign-name: campaign-name,
      focus-area: focus-area,
      organizer: organizer,
      launch-date: stacks-block-height,
      supporters: u0,
      goal-description: goal-description,
      status: "active"
    })
    (var-set campaign-nonce (+ campaign-id u1))
    (ok campaign-id)
  )
)

;; Support advocacy campaign
(define-public (support-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? advocacy-campaigns campaign-id) err-not-found))
    )
    (asserts! (is-eq (get status campaign) "active") err-invalid-input)
    (ok (map-set advocacy-campaigns campaign-id
      (merge campaign { supporters: (+ (get supporters campaign) u1) })))
  )
)

;; Allocate resources to program
(define-public (allocate-resources
    (resource-type (string-ascii 50))
    (amount uint)
    (recipient-program uint))
  (let
    (
      (resource-id (var-get resource-nonce))
      (distributor tx-sender)
      (program (unwrap! (map-get? health-programs recipient-program) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (map-set resource-distributions resource-id {
      resource-type: resource-type,
      amount: amount,
      recipient-program: recipient-program,
      distributor: distributor,
      distribution-date: stacks-block-height,
      approved: true
    })
    (map-set health-programs recipient-program
      (merge program { resources-allocated: (+ (get resources-allocated program) amount) }))
    (var-set resource-nonce (+ resource-id u1))
    (ok resource-id)
  )
)

;; Enroll in health program
(define-public (enroll-in-program (program-id uint))
  (let
    (
      (participant tx-sender)
      (program (unwrap! (map-get? health-programs program-id) err-not-found))
    )
    (asserts! (get active program) err-invalid-input)
    (map-set program-participants { program-id: program-id, participant: participant }
      { enrolled-at: stacks-block-height, active: true, services-received: u0 })
    (map-set health-programs program-id
      (merge program { participants: (+ (get participants program) u1) }))
    (ok true)
  )
)

;; Record service delivery
(define-public (record-service (program-id uint) (participant principal))
  (let
    (
      (program (unwrap! (map-get? health-programs program-id) err-not-found))
      (enrollment (unwrap! (map-get? program-participants
        { program-id: program-id, participant: participant }) err-not-found))
    )
    (asserts! (is-eq (get coordinator program) tx-sender) err-unauthorized)
    (ok (map-set program-participants { program-id: program-id, participant: participant }
      (merge enrollment { services-received: (+ (get services-received enrollment) u1) })))
  )
)

;; Update health disparity metrics
(define-public (update-disparity-metric
    (program-id uint)
    (metric-type (string-ascii 50))
    (baseline-value uint)
    (current-value uint))
  (let
    (
      (program (unwrap! (map-get? health-programs program-id) err-not-found))
      (improvement (if (> baseline-value u0)
        (/ (* (- baseline-value current-value) u100) baseline-value)
        u0))
    )
    (asserts! (is-eq (get coordinator program) tx-sender) err-unauthorized)
    (ok (map-set disparity-metrics { program-id: program-id, metric-type: metric-type }
      {
        baseline-value: baseline-value,
        current-value: current-value,
        improvement-percent: improvement,
        last-updated: stacks-block-height
      }))
  )
)

;; read only functions

(define-read-only (get-health-program (program-id uint))
  (map-get? health-programs program-id)
)

(define-read-only (get-healthcare-provider (provider-id uint))
  (map-get? healthcare-providers provider-id)
)

(define-read-only (get-advocacy-campaign (campaign-id uint))
  (map-get? advocacy-campaigns campaign-id)
)

(define-read-only (get-resource-distribution (resource-id uint))
  (map-get? resource-distributions resource-id)
)

(define-read-only (get-disparity-metric (program-id uint) (metric-type (string-ascii 50)))
  (map-get? disparity-metrics { program-id: program-id, metric-type: metric-type })
)

(define-read-only (get-program-enrollment (program-id uint) (participant principal))
  (map-get? program-participants { program-id: program-id, participant: participant })
)

(define-read-only (get-program-count)
  (ok (var-get program-nonce))
)

(define-read-only (get-provider-count)
  (ok (var-get provider-nonce))
)

(define-read-only (get-campaign-count)
  (ok (var-get campaign-nonce))
)
