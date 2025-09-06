;; Solar Installation Platform - Residential Solar Project Manager
;; This contract manages the complete lifecycle of residential solar installations
;; from initial site assessment through final installation coordination

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROJECT_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_INVALID_ASSESSMENT (err u103))
(define-constant ERR_PERMIT_REQUIRED (err u104))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u105))

;; Project Status Types
(define-constant STATUS_REGISTERED u0)
(define-constant STATUS_ASSESSED u1)
(define-constant STATUS_DESIGNED u2)
(define-constant STATUS_PERMITTED u3)
(define-constant STATUS_SCHEDULED u4)
(define-constant STATUS_IN_PROGRESS u5)
(define-constant STATUS_COMPLETED u6)
(define-constant STATUS_CANCELLED u7)

;; Data Variables
(define-data-var project-counter uint u0)
(define-data-var total-capacity-installed uint u0)

;; Data Maps
(define-map projects
  uint
  {
    homeowner: principal,
    address: (string-ascii 200),
    status: uint,
    assessment-score: uint,
    system-size-kw: uint,
    estimated-cost: uint,
    permit-id: (optional (string-ascii 50)),
    installer: (optional principal),
    installation-date: (optional uint),
    completion-date: (optional uint),
    created-at: uint
  }
)

(define-map assessments
  uint
  {
    roof-condition: uint,     ;; 1-10 scale
    sun-exposure: uint,       ;; 1-10 scale
    electrical-capacity: uint, ;; 1-10 scale
    structural-integrity: uint, ;; 1-10 scale
    assessor: principal,
    assessment-date: uint,
    notes: (string-ascii 500)
  }
)

(define-map system-designs
  uint
  {
    panel-count: uint,
    panel-type: (string-ascii 50),
    inverter-type: (string-ascii 50),
    estimated-annual-kwh: uint,
    designer: principal,
    design-date: uint,
    installation-timeline-days: uint
  }
)

(define-map payments
  uint
  {
    deposit-amount: uint,
    total-amount: uint,
    paid-amount: uint,
    payment-schedule: (list 5 uint),
    last-payment-date: (optional uint)
  }
)

(define-map authorized-installers principal bool)
(define-map authorized-assessors principal bool)
(define-map authorized-designers principal bool)

;; Authorization Functions
(define-public (authorize-installer (installer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-installers installer true))
  )
)

(define-public (authorize-assessor (assessor principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-assessors assessor true))
  )
)

(define-public (authorize-designer (designer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-designers designer true))
  )
)

;; Project Registration
(define-public (register-project (address (string-ascii 200)))
  (let
    (
      (project-id (+ (var-get project-counter) u1))
    )
    (map-set projects project-id
      {
        homeowner: tx-sender,
        address: address,
        status: STATUS_REGISTERED,
        assessment-score: u0,
        system-size-kw: u0,
        estimated-cost: u0,
        permit-id: none,
        installer: none,
        installation-date: none,
        completion-date: none,
        created-at: stacks-block-height
      }
    )
    (var-set project-counter project-id)
    (ok project-id)
  )
)

;; Site Assessment
(define-public (submit-site-assessment 
    (project-id uint)
    (roof-condition uint)
    (sun-exposure uint)
    (electrical-capacity uint)
    (structural-integrity uint)
    (notes (string-ascii 500))
  )
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
      (assessment-score (/ (+ roof-condition sun-exposure electrical-capacity structural-integrity) u4))
    )
    (asserts! (default-to false (map-get? authorized-assessors tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_REGISTERED) ERR_INVALID_STATUS)
    (asserts! (and (<= roof-condition u10) (>= roof-condition u1)) ERR_INVALID_ASSESSMENT)
    (asserts! (and (<= sun-exposure u10) (>= sun-exposure u1)) ERR_INVALID_ASSESSMENT)
    (asserts! (and (<= electrical-capacity u10) (>= electrical-capacity u1)) ERR_INVALID_ASSESSMENT)
    (asserts! (and (<= structural-integrity u10) (>= structural-integrity u1)) ERR_INVALID_ASSESSMENT)
    
    (map-set assessments project-id
      {
        roof-condition: roof-condition,
        sun-exposure: sun-exposure,
        electrical-capacity: electrical-capacity,
        structural-integrity: structural-integrity,
        assessor: tx-sender,
        assessment-date: stacks-block-height,
        notes: notes
      }
    )
    
    (map-set projects project-id
      (merge project { status: STATUS_ASSESSED, assessment-score: assessment-score })
    )
    
    (ok assessment-score)
  )
)

;; System Design
(define-public (submit-system-design
    (project-id uint)
    (panel-count uint)
    (panel-type (string-ascii 50))
    (inverter-type (string-ascii 50))
    (estimated-annual-kwh uint)
    (installation-timeline-days uint)
    (system-size-kw uint)
    (estimated-cost uint)
  )
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (default-to false (map-get? authorized-designers tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_ASSESSED) ERR_INVALID_STATUS)
    (asserts! (>= (get assessment-score project) u6) ERR_INVALID_ASSESSMENT) ;; Minimum 6/10 assessment score
    
    (map-set system-designs project-id
      {
        panel-count: panel-count,
        panel-type: panel-type,
        inverter-type: inverter-type,
        estimated-annual-kwh: estimated-annual-kwh,
        designer: tx-sender,
        design-date: stacks-block-height,
        installation-timeline-days: installation-timeline-days
      }
    )
    
    (map-set projects project-id
      (merge project { 
        status: STATUS_DESIGNED, 
        system-size-kw: system-size-kw,
        estimated-cost: estimated-cost 
      })
    )
    
    (ok true)
  )
)

;; Permit Processing
(define-public (submit-permit (project-id uint) (permit-id (string-ascii 50)))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get homeowner project)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_DESIGNED) ERR_INVALID_STATUS)
    
    (map-set projects project-id
      (merge project { status: STATUS_PERMITTED, permit-id: (some permit-id) })
    )
    
    (ok true)
  )
)

;; Installation Coordination
(define-public (assign-installer (project-id uint) (installer principal))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (default-to false (map-get? authorized-installers installer)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_PERMITTED) ERR_INVALID_STATUS)
    
    (map-set projects project-id
      (merge project { installer: (some installer) })
    )
    
    (ok true)
  )
)

(define-public (schedule-installation (project-id uint) (installation-date uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (unwrap! (get installer project) ERR_NOT_AUTHORIZED)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_PERMITTED) ERR_INVALID_STATUS)
    
    (map-set projects project-id
      (merge project { 
        status: STATUS_SCHEDULED, 
        installation-date: (some installation-date) 
      })
    )
    
    (ok true)
  )
)

(define-public (start-installation (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (unwrap! (get installer project) ERR_NOT_AUTHORIZED)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_SCHEDULED) ERR_INVALID_STATUS)
    
    (map-set projects project-id
      (merge project { status: STATUS_IN_PROGRESS })
    )
    
    (ok true)
  )
)

(define-public (complete-installation (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
      (system-size (get system-size-kw project))
    )
    (asserts! (is-eq tx-sender (unwrap! (get installer project) ERR_NOT_AUTHORIZED)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_IN_PROGRESS) ERR_INVALID_STATUS)
    
    (map-set projects project-id
      (merge project { 
        status: STATUS_COMPLETED, 
        completion-date: (some stacks-block-height)
      })
    )
    
    (var-set total-capacity-installed (+ (var-get total-capacity-installed) system-size))
    
    (ok true)
  )
)

;; Payment Management
(define-public (setup-payment-plan
    (project-id uint)
    (deposit-amount uint)
    (total-amount uint)
    (payment-schedule (list 5 uint))
  )
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get homeowner project)) ERR_NOT_AUTHORIZED)
    (asserts! (>= (get status project) STATUS_DESIGNED) ERR_INVALID_STATUS)
    
    (map-set payments project-id
      {
        deposit-amount: deposit-amount,
        total-amount: total-amount,
        paid-amount: u0,
        payment-schedule: payment-schedule,
        last-payment-date: none
      }
    )
    
    (ok true)
  )
)

;; Query Functions
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-assessment (project-id uint))
  (map-get? assessments project-id)
)

(define-read-only (get-system-design (project-id uint))
  (map-get? system-designs project-id)
)

(define-read-only (get-payment-info (project-id uint))
  (map-get? payments project-id)
)

(define-read-only (get-total-projects)
  (var-get project-counter)
)

(define-read-only (get-total-capacity)
  (var-get total-capacity-installed)
)

(define-read-only (is-authorized-installer (installer principal))
  (default-to false (map-get? authorized-installers installer))
)

(define-read-only (is-authorized-assessor (assessor principal))
  (default-to false (map-get? authorized-assessors assessor))
)

(define-read-only (is-authorized-designer (designer principal))
  (default-to false (map-get? authorized-designers designer))
)


;; title: solar-manager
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

