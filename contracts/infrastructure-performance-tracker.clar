;; Infrastructure Performance Tracker Smart Contract
;; Tracks infrastructure KPIs, verifies performance metrics, releases milestone payments,
;; manages default procedures, and distributes returns

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-milestone-incomplete (err u104))
(define-constant err-already-completed (err u105))
(define-constant err-in-default (err u106))

;; Project Status
(define-constant status-pending u1)
(define-constant status-active u2)
(define-constant status-completed u3)
(define-constant status-defaulted u4)

;; Data Variables
(define-data-var project-nonce uint u0)
(define-data-var milestone-nonce uint u0)
(define-data-var kpi-nonce uint u0)

;; Data Maps

;; Project Registry
(define-map projects
  { project-id: uint }
  {
    municipality: principal,
    project-name: (string-ascii 200),
    total-financing: uint,
    disbursed-amount: uint,
    status: uint,
    start-date: uint,
    target-completion: uint,
    performance-score: uint,
    created-at: uint
  }
)

;; Investors
(define-map project-investors
  { project-id: uint, investor: principal }
  { investment-amount: uint, returns-received: uint }
)

;; Track all investors for a project
(define-map investor-list
  { project-id: uint, index: uint }
  { investor: principal }
)

(define-map investor-count
  { project-id: uint }
  { count: uint }
)

;; Milestones
(define-map milestones
  { milestone-id: uint }
  {
    project-id: uint,
    description: (string-ascii 500),
    target-kpis: (string-ascii 200),
    payment-amount: uint,
    achieved: bool,
    verified-at: (optional uint),
    verified-by: (optional principal)
  }
)

;; KPI Measurements
(define-map kpi-measurements
  { kpi-id: uint }
  {
    project-id: uint,
    milestone-id: uint,
    metric-name: (string-ascii 100),
    target-value: uint,
    actual-value: uint,
    measurement-date: uint,
    verified-by: principal
  }
)

;; Performance Reports
(define-map performance-reports
  { project-id: uint, period: uint }
  {
    water-quality-score: uint,
    service-coverage: uint,
    efficiency-rating: uint,
    overall-performance: uint,
    reported-at: uint
  }
)

;; Read-only functions

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? milestones { milestone-id: milestone-id })
)

(define-read-only (get-kpi-measurement (kpi-id uint))
  (map-get? kpi-measurements { kpi-id: kpi-id })
)

(define-read-only (get-investor-stake (project-id uint) (investor principal))
  (map-get? project-investors { project-id: project-id, investor: investor })
)

(define-read-only (get-performance-report (project-id uint) (period uint))
  (map-get? performance-reports { project-id: project-id, period: period })
)

;; Public functions

;; Create infrastructure project
(define-public (create-project
    (municipality principal)
    (project-name (string-ascii 200))
    (total-financing uint)
    (target-completion uint)
  )
  (let
    (
      (new-project-id (+ (var-get project-nonce) u1))
    )
    (asserts! (> total-financing u0) err-insufficient-funds)
    
    (map-set projects
      { project-id: new-project-id }
      {
        municipality: municipality,
        project-name: project-name,
        total-financing: total-financing,
        disbursed-amount: u0,
        status: status-pending,
        start-date: block-height,
        target-completion: target-completion,
        performance-score: u0,
        created-at: block-height
      }
    )
    
    (map-set investor-count
      { project-id: new-project-id }
      { count: u0 }
    )
    
    (var-set project-nonce new-project-id)
    (ok new-project-id)
  )
)

;; Add investor to project
(define-public (invest-in-project (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (existing-stake (map-get? project-investors { project-id: project-id, investor: tx-sender }))
      (inv-count (default-to { count: u0 } (map-get? investor-count { project-id: project-id })))
    )
    (asserts! (> amount u0) err-insufficient-funds)
    
    ;; Transfer investment
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Record investment
    (match existing-stake
      stake (map-set project-investors
              { project-id: project-id, investor: tx-sender }
              { 
                investment-amount: (+ (get investment-amount stake) amount),
                returns-received: (get returns-received stake)
              })
      (begin
        (map-set project-investors
          { project-id: project-id, investor: tx-sender }
          { investment-amount: amount, returns-received: u0 })
        (map-set investor-list
          { project-id: project-id, index: (get count inv-count) }
          { investor: tx-sender })
        (map-set investor-count
          { project-id: project-id }
          { count: (+ (get count inv-count) u1) })
      )
    )
    
    (ok true)
  )
)

;; Create milestone
(define-public (create-milestone
    (project-id uint)
    (description (string-ascii 500))
    (target-kpis (string-ascii 200))
    (payment-amount uint)
  )
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (new-milestone-id (+ (var-get milestone-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set milestones
      { milestone-id: new-milestone-id }
      {
        project-id: project-id,
        description: description,
        target-kpis: target-kpis,
        payment-amount: payment-amount,
        achieved: false,
        verified-at: none,
        verified-by: none
      }
    )
    
    (var-set milestone-nonce new-milestone-id)
    (ok new-milestone-id)
  )
)

;; Record KPI measurement
(define-public (record-kpi
    (project-id uint)
    (milestone-id uint)
    (metric-name (string-ascii 100))
    (target-value uint)
    (actual-value uint)
  )
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (new-kpi-id (+ (var-get kpi-nonce) u1))
    )
    (map-set kpi-measurements
      { kpi-id: new-kpi-id }
      {
        project-id: project-id,
        milestone-id: milestone-id,
        metric-name: metric-name,
        target-value: target-value,
        actual-value: actual-value,
        measurement-date: block-height,
        verified-by: tx-sender
      }
    )
    
    (var-set kpi-nonce new-kpi-id)
    (ok new-kpi-id)
  )
)

;; Verify milestone completion and release payment
(define-public (verify-milestone (milestone-id uint))
  (let
    (
      (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) err-not-found))
      (project (unwrap! (map-get? projects { project-id: (get project-id milestone) }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get achieved milestone)) err-already-completed)
    (asserts! (not (is-eq (get status project) status-defaulted)) err-in-default)
    
    ;; Mark milestone as achieved
    (map-set milestones
      { milestone-id: milestone-id }
      (merge milestone {
        achieved: true,
        verified-at: (some block-height),
        verified-by: (some tx-sender)
      })
    )
    
    ;; Release payment to municipality
    (try! (as-contract (stx-transfer? 
      (get payment-amount milestone)
      tx-sender
      (get municipality project)
    )))
    
    ;; Update project
    (map-set projects
      { project-id: (get project-id milestone) }
      (merge project {
        disbursed-amount: (+ (get disbursed-amount project) (get payment-amount milestone))
      })
    )
    
    (ok true)
  )
)

;; Record performance report
(define-public (record-performance
    (project-id uint)
    (period uint)
    (water-quality-score uint)
    (service-coverage uint)
    (efficiency-rating uint)
  )
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (overall (/ (+ water-quality-score service-coverage efficiency-rating) u3))
    )
    (map-set performance-reports
      { project-id: project-id, period: period }
      {
        water-quality-score: water-quality-score,
        service-coverage: service-coverage,
        efficiency-rating: efficiency-rating,
        overall-performance: overall,
        reported-at: block-height
      }
    )
    
    ;; Update project performance score
    (map-set projects
      { project-id: project-id }
      (merge project { performance-score: overall })
    )
    
    (ok true)
  )
)

;; Mark project as completed
(define-public (complete-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (is-eq (get status project) status-defaulted)) err-in-default)
    
    (map-set projects
      { project-id: project-id }
      (merge project { status: status-completed })
    )
    
    (ok true)
  )
)

;; Declare default
(define-public (declare-default (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set projects
      { project-id: project-id }
      (merge project { status: status-defaulted })
    )
    
    (ok true)
  )
)

;; Distribute returns to investors
(define-public (distribute-returns (project-id uint) (total-returns uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get municipality project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-completed) err-milestone-incomplete)
    
    ;; Transfer returns to contract for distribution
    (try! (stx-transfer? total-returns tx-sender (as-contract tx-sender)))
    
    (ok true)
  )
)


;; title: infrastructure-performance-tracker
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

