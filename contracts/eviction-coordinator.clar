;; title: eviction-coordinator
;; version: 1.0.0
;; summary: Smart contract for coordinating commercial property eviction processes
;; description: Manages legal notices, court filings, hearing schedules, and ensures lawful tenant removal procedures

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_CASE_NOT_FOUND (err u101))
(define-constant ERR_NOTICE_NOT_FOUND (err u102))
(define-constant ERR_HEARING_NOT_FOUND (err u103))
(define-constant ERR_PROPERTY_NOT_FOUND (err u104))
(define-constant ERR_INVALID_STATUS (err u105))
(define-constant ERR_ATTORNEY_NOT_FOUND (err u106))

;; Case status constants
(define-constant STATUS_NOTICE_PENDING u1)
(define-constant STATUS_NOTICE_DELIVERED u2)
(define-constant STATUS_COURT_FILED u3)
(define-constant STATUS_HEARING_SCHEDULED u4)
(define-constant STATUS_JUDGMENT_OBTAINED u5)
(define-constant STATUS_LOCKOUT_SCHEDULED u6)
(define-constant STATUS_COMPLETED u7)
(define-constant STATUS_DISMISSED u8)

;; Notice type constants
(define-constant NOTICE_PAY_OR_QUIT u1)
(define-constant NOTICE_CURE_OR_QUIT u2)
(define-constant NOTICE_UNCONDITIONAL u3)

;; Data Variables
(define-data-var case-id-nonce uint u0)
(define-data-var notice-id-nonce uint u0)
(define-data-var hearing-id-nonce uint u0)
(define-data-var property-id-nonce uint u0)
(define-data-var attorney-id-nonce uint u0)
(define-data-var total-evictions uint u0)

;; Data Maps

;; Property registry
(define-map properties
  { property-id: uint }
  {
    address: (string-ascii 200),
    tenant-name: (string-ascii 100),
    lease-start: uint,
    lease-end: uint,
    monthly-rent: uint,
    active-case: (optional uint),
    created-at: uint
  }
)

;; Eviction cases
(define-map cases
  { case-id: uint }
  {
    property-id: uint,
    reason: (string-ascii 500),
    status: uint,
    attorney-id: (optional uint),
    case-number: (string-ascii 50),
    filed-date: uint,
    total-owed: uint,
    initiated-at: uint,
    completed-at: uint
  }
)

;; Legal notices
(define-map notices
  { notice-id: uint }
  {
    case-id: uint,
    notice-type: uint,
    delivery-method: (string-ascii 100),
    delivery-date: uint,
    cure-deadline: uint,
    delivered-by: principal,
    proof-of-service: (string-ascii 200),
    acknowledged: bool,
    created-at: uint
  }
)

;; Court hearings
(define-map hearings
  { hearing-id: uint }
  {
    case-id: uint,
    hearing-date: uint,
    court-location: (string-ascii 200),
    judge-name: (string-ascii 100),
    outcome: (string-ascii 500),
    judgment-for-plaintiff: bool,
    judgment-amount: uint,
    scheduled-at: uint
  }
)

;; Attorney registry
(define-map attorneys
  { attorney-id: uint }
  {
    name: (string-ascii 100),
    bar-number: (string-ascii 50),
    contact: (string-ascii 100),
    cases-handled: uint,
    active: bool,
    registered-at: uint
  }
)

;; Case statistics
(define-map case-statistics
  { case-id: uint }
  {
    total-notices: uint,
    total-hearings: uint,
    days-to-completion: uint,
    total-costs: uint
  }
)

;; Public Functions

;; Register property
(define-public (register-property (address (string-ascii 200)) (tenant-name (string-ascii 100)) (lease-start uint) (lease-end uint) (monthly-rent uint))
  (let
    (
      (new-property-id (+ (var-get property-id-nonce) u1))
      (current-time block-height)
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set properties
      { property-id: new-property-id }
      {
        address: address,
        tenant-name: tenant-name,
        lease-start: lease-start,
        lease-end: lease-end,
        monthly-rent: monthly-rent,
        active-case: none,
        created-at: current-time
      }
    )
    
    (var-set property-id-nonce new-property-id)
    (ok new-property-id)
  )
)

;; Initiate eviction case
(define-public (initiate-eviction (property-id uint) (reason (string-ascii 500)) (total-owed uint))
  (let
    (
      (new-case-id (+ (var-get case-id-nonce) u1))
      (current-time block-height)
      (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set cases
      { case-id: new-case-id }
      {
        property-id: property-id,
        reason: reason,
        status: STATUS_NOTICE_PENDING,
        attorney-id: none,
        case-number: "",
        filed-date: u0,
        total-owed: total-owed,
        initiated-at: current-time,
        completed-at: u0
      }
    )
    
    (map-set properties
      { property-id: property-id }
      (merge property {
        active-case: (some new-case-id)
      })
    )
    
    (map-set case-statistics
      { case-id: new-case-id }
      {
        total-notices: u0,
        total-hearings: u0,
        days-to-completion: u0,
        total-costs: u0
      }
    )
    
    (var-set case-id-nonce new-case-id)
    (ok new-case-id)
  )
)

;; Deliver legal notice
(define-public (deliver-notice (case-id uint) (notice-type uint) (delivery-method (string-ascii 100)) (cure-deadline uint) (proof-of-service (string-ascii 200)))
  (let
    (
      (new-notice-id (+ (var-get notice-id-nonce) u1))
      (current-time block-height)
      (case-data (unwrap! (map-get? cases { case-id: case-id }) ERR_CASE_NOT_FOUND))
      (stats (unwrap! (map-get? case-statistics { case-id: case-id }) ERR_CASE_NOT_FOUND))
    )
    
    (map-set notices
      { notice-id: new-notice-id }
      {
        case-id: case-id,
        notice-type: notice-type,
        delivery-method: delivery-method,
        delivery-date: current-time,
        cure-deadline: cure-deadline,
        delivered-by: tx-sender,
        proof-of-service: proof-of-service,
        acknowledged: false,
        created-at: current-time
      }
    )
    
    (map-set cases
      { case-id: case-id }
      (merge case-data {
        status: STATUS_NOTICE_DELIVERED
      })
    )
    
    (map-set case-statistics
      { case-id: case-id }
      (merge stats {
        total-notices: (+ (get total-notices stats) u1)
      })
    )
    
    (var-set notice-id-nonce new-notice-id)
    (ok new-notice-id)
  )
)

;; File court case
(define-public (file-court-case (case-id uint) (case-number (string-ascii 50)) (attorney-id (optional uint)))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) ERR_CASE_NOT_FOUND))
      (current-time block-height)
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set cases
      { case-id: case-id }
      (merge case-data {
        status: STATUS_COURT_FILED,
        case-number: case-number,
        attorney-id: attorney-id,
        filed-date: current-time
      })
    )
    (ok true)
  )
)

;; Schedule hearing
(define-public (schedule-hearing (case-id uint) (hearing-date uint) (court-location (string-ascii 200)) (judge-name (string-ascii 100)))
  (let
    (
      (new-hearing-id (+ (var-get hearing-id-nonce) u1))
      (current-time block-height)
      (case-data (unwrap! (map-get? cases { case-id: case-id }) ERR_CASE_NOT_FOUND))
      (stats (unwrap! (map-get? case-statistics { case-id: case-id }) ERR_CASE_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set hearings
      { hearing-id: new-hearing-id }
      {
        case-id: case-id,
        hearing-date: hearing-date,
        court-location: court-location,
        judge-name: judge-name,
        outcome: "",
        judgment-for-plaintiff: false,
        judgment-amount: u0,
        scheduled-at: current-time
      }
    )
    
    (map-set cases
      { case-id: case-id }
      (merge case-data {
        status: STATUS_HEARING_SCHEDULED
      })
    )
    
    (map-set case-statistics
      { case-id: case-id }
      (merge stats {
        total-hearings: (+ (get total-hearings stats) u1)
      })
    )
    
    (var-set hearing-id-nonce new-hearing-id)
    (ok new-hearing-id)
  )
)

;; Record judgment
(define-public (record-judgment (hearing-id uint) (outcome (string-ascii 500)) (judgment-for-plaintiff bool) (judgment-amount uint))
  (let
    (
      (hearing (unwrap! (map-get? hearings { hearing-id: hearing-id }) ERR_HEARING_NOT_FOUND))
      (case-data (unwrap! (map-get? cases { case-id: (get case-id hearing) }) ERR_CASE_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set hearings
      { hearing-id: hearing-id }
      (merge hearing {
        outcome: outcome,
        judgment-for-plaintiff: judgment-for-plaintiff,
        judgment-amount: judgment-amount
      })
    )
    
    (map-set cases
      { case-id: (get case-id hearing) }
      (merge case-data {
        status: (if judgment-for-plaintiff STATUS_JUDGMENT_OBTAINED STATUS_DISMISSED)
      })
    )
    (ok true)
  )
)

;; Register attorney
(define-public (register-attorney (name (string-ascii 100)) (bar-number (string-ascii 50)) (contact (string-ascii 100)))
  (let
    (
      (new-attorney-id (+ (var-get attorney-id-nonce) u1))
      (current-time block-height)
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set attorneys
      { attorney-id: new-attorney-id }
      {
        name: name,
        bar-number: bar-number,
        contact: contact,
        cases-handled: u0,
        active: true,
        registered-at: current-time
      }
    )
    
    (var-set attorney-id-nonce new-attorney-id)
    (ok new-attorney-id)
  )
)

;; Complete eviction
(define-public (complete-eviction (case-id uint))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) ERR_CASE_NOT_FOUND))
      (current-time block-height)
      (days-elapsed (- current-time (get initiated-at case-data)))
      (stats (unwrap! (map-get? case-statistics { case-id: case-id }) ERR_CASE_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set cases
      { case-id: case-id }
      (merge case-data {
        status: STATUS_COMPLETED,
        completed-at: current-time
      })
    )
    
    (map-set case-statistics
      { case-id: case-id }
      (merge stats {
        days-to-completion: days-elapsed
      })
    )
    
    (var-set total-evictions (+ (var-get total-evictions) u1))
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-property (property-id uint))
  (ok (map-get? properties { property-id: property-id }))
)

(define-read-only (get-case (case-id uint))
  (ok (map-get? cases { case-id: case-id }))
)

(define-read-only (get-notice (notice-id uint))
  (ok (map-get? notices { notice-id: notice-id }))
)

(define-read-only (get-hearing (hearing-id uint))
  (ok (map-get? hearings { hearing-id: hearing-id }))
)

(define-read-only (get-attorney (attorney-id uint))
  (ok (map-get? attorneys { attorney-id: attorney-id }))
)

(define-read-only (get-case-statistics (case-id uint))
  (ok (map-get? case-statistics { case-id: case-id }))
)

(define-read-only (get-total-evictions)
  (ok (var-get total-evictions))
)

(define-read-only (get-property-count)
  (ok (var-get property-id-nonce))
)

(define-read-only (get-case-count)
  (ok (var-get case-id-nonce))
)

