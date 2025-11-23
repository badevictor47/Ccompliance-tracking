;; title: heartworm-compliance-coordinator
;; version: 1.0.0
;; summary: Preventive care platform for heartworm medication compliance
;; description: Track prevention compliance, send medication reminders, coordinate refills, educate owners, and reduce disease incidence

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-date (err u104))
(define-constant err-not-due (err u105))

;; Compliance status
(define-constant status-compliant u1)
(define-constant status-overdue u2)
(define-constant status-at-risk u3)
(define-constant status-non-compliant u4)

;; Reminder types
(define-constant reminder-scheduled u1)
(define-constant reminder-overdue u2)
(define-constant reminder-critical u3)

;; Data Variables
(define-data-var pet-counter uint u0)
(define-data-var dose-counter uint u0)
(define-data-var reminder-counter uint u0)
(define-data-var total-compliant-pets uint u0)
(define-data-var total-heartworm-cases uint u0)

;; Data Maps

;; Pet prevention records
(define-map pet-records
  { pet-id: uint }
  {
    pet-name: (string-ascii 100),
    owner: principal,
    registered-at: uint,
    last-dose-date: (optional uint),
    next-dose-due: (optional uint),
    compliance-status: uint,
    total-doses: uint,
    missed-doses: uint,
    current-medication: (string-ascii 100),
    veterinarian: principal
  }
)

;; Dose administration records
(define-map dose-records
  { dose-id: uint }
  {
    pet-id: uint,
    administered-date: uint,
    administered-by: principal,
    medication-type: (string-ascii 100),
    next-due-date: uint,
    notes: (optional (string-ascii 200))
  }
)

;; Reminder records
(define-map reminders
  { reminder-id: uint }
  {
    pet-id: uint,
    owner: principal,
    scheduled-date: uint,
    reminder-type: uint,
    sent: bool,
    sent-at: (optional uint),
    responded: bool,
    response-date: (optional uint)
  }
)

;; Refill tracking
(define-map refill-records
  { pet-id: uint }
  {
    current-supply: uint,
    refill-due-date: uint,
    auto-refill-enabled: bool,
    pharmacy: (optional (string-ascii 100)),
    last-refill-date: (optional uint)
  }
)

;; Owner education tracking
(define-map education-records
  { owner: principal }
  {
    resources-provided: uint,
    last-education-date: uint,
    topics-covered: (list 5 (string-ascii 50)),
    compliance-improved: bool
  }
)

;; Practice statistics
(define-map practice-stats
  { period: uint }
  {
    total-pets-enrolled: uint,
    compliant-pets: uint,
    heartworm-cases: uint,
    compliance-rate: uint,
    prevention-effectiveness: uint
  }
)

;; Public Functions

;; Register a new pet for heartworm prevention
(define-public (register-pet
    (pet-name (string-ascii 100))
    (owner principal)
    (medication (string-ascii 100))
    (first-dose-date uint))
  (let
    (
      (new-pet-id (+ (var-get pet-counter) u1))
      (current-time block-height)
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    ;; Create pet record
    (map-set pet-records
      { pet-id: new-pet-id }
      {
        pet-name: pet-name,
        owner: owner,
        registered-at: current-time,
        last-dose-date: (some first-dose-date),
        next-dose-due: (some (+ first-dose-date u30)),
        compliance-status: status-compliant,
        total-doses: u0,
        missed-doses: u0,
        current-medication: medication,
        veterinarian: tx-sender
      }
    )
    
    ;; Initialize refill tracking
    (map-set refill-records
      { pet-id: new-pet-id }
      {
        current-supply: u12,
        refill-due-date: (+ current-time u360),
        auto-refill-enabled: false,
        pharmacy: none,
        last-refill-date: (some current-time)
      }
    )
    
    (var-set pet-counter new-pet-id)
    (ok new-pet-id)
  )
)

;; Record dose administration
(define-public (administer-dose
    (pet-id uint)
    (admin-date uint)
    (medication (string-ascii 100))
    (notes (optional (string-ascii 200))))
  (let
    (
      (pet (unwrap! (map-get? pet-records { pet-id: pet-id }) err-not-found))
      (new-dose-id (+ (var-get dose-counter) u1))
      (next-due (+ admin-date u30))
    )
    ;; Record dose
    (map-set dose-records
      { dose-id: new-dose-id }
      {
        pet-id: pet-id,
        administered-date: admin-date,
        administered-by: tx-sender,
        medication-type: medication,
        next-due-date: next-due,
        notes: notes
      }
    )
    
    ;; Update pet record
    (map-set pet-records
      { pet-id: pet-id }
      (merge pet {
        last-dose-date: (some admin-date),
        next-dose-due: (some next-due),
        total-doses: (+ (get total-doses pet) u1),
        compliance-status: status-compliant
      })
    )
    
    ;; Update refill supply
    (let
      (
        (refill (unwrap! (map-get? refill-records { pet-id: pet-id }) err-not-found))
      )
      (if (> (get current-supply refill) u0)
        (map-set refill-records
          { pet-id: pet-id }
          (merge refill { current-supply: (- (get current-supply refill) u1) })
        )
        true
      )
    )
    
    (var-set dose-counter new-dose-id)
    (ok new-dose-id)
  )
)

;; Send medication reminder
(define-public (send-reminder (pet-id uint) (reminder-type uint))
  (let
    (
      (pet (unwrap! (map-get? pet-records { pet-id: pet-id }) err-not-found))
      (new-reminder-id (+ (var-get reminder-counter) u1))
      (current-time block-height)
    )
    (map-set reminders
      { reminder-id: new-reminder-id }
      {
        pet-id: pet-id,
        owner: (get owner pet),
        scheduled-date: current-time,
        reminder-type: reminder-type,
        sent: true,
        sent-at: (some current-time),
        responded: false,
        response-date: none
      }
    )
    
    (var-set reminder-counter new-reminder-id)
    (ok new-reminder-id)
  )
)

;; Record reminder response
(define-public (record-reminder-response (reminder-id uint))
  (let
    (
      (reminder (unwrap! (map-get? reminders { reminder-id: reminder-id }) err-not-found))
      (current-time block-height)
    )
    (asserts! (is-eq tx-sender (get owner reminder)) err-unauthorized)
    
    (map-set reminders
      { reminder-id: reminder-id }
      (merge reminder {
        responded: true,
        response-date: (some current-time)
      })
    )
    (ok true)
  )
)

;; Enable auto-refill
(define-public (enable-auto-refill (pet-id uint) (pharmacy (string-ascii 100)))
  (let
    (
      (pet (unwrap! (map-get? pet-records { pet-id: pet-id }) err-not-found))
      (refill (unwrap! (map-get? refill-records { pet-id: pet-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner pet)) err-unauthorized)
    
    (map-set refill-records
      { pet-id: pet-id }
      (merge refill {
        auto-refill-enabled: true,
        pharmacy: (some pharmacy)
      })
    )
    (ok true)
  )
)

;; Process refill
(define-public (process-refill (pet-id uint) (quantity uint))
  (let
    (
      (refill (unwrap! (map-get? refill-records { pet-id: pet-id }) err-not-found))
      (current-time block-height)
    )
    (map-set refill-records
      { pet-id: pet-id }
      (merge refill {
        current-supply: (+ (get current-supply refill) quantity),
        last-refill-date: (some current-time),
        refill-due-date: (+ current-time (* quantity u30))
      })
    )
    (ok true)
  )
)

;; Mark missed dose
(define-public (mark-missed-dose (pet-id uint))
  (let
    (
      (pet (unwrap! (map-get? pet-records { pet-id: pet-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set pet-records
      { pet-id: pet-id }
      (merge pet {
        missed-doses: (+ (get missed-doses pet) u1),
        compliance-status: (if (> (get missed-doses pet) u2) status-non-compliant status-overdue)
      })
    )
    (ok true)
  )
)

;; Report heartworm case
(define-public (report-heartworm-case (pet-id uint))
  (let
    (
      (pet (unwrap! (map-get? pet-records { pet-id: pet-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (var-set total-heartworm-cases (+ (var-get total-heartworm-cases) u1))
    (ok true)
  )
)

;; Provide owner education
(define-public (provide-education
    (owner principal)
    (topics (list 5 (string-ascii 50))))
  (let
    (
      (current-time block-height)
      (existing (map-get? education-records { owner: owner }))
    )
    (map-set education-records
      { owner: owner }
      {
        resources-provided: (+ (default-to u0 (get resources-provided existing)) u1),
        last-education-date: current-time,
        topics-covered: topics,
        compliance-improved: false
      }
    )
    (ok true)
  )
)

;; Read-Only Functions

;; Get pet record
(define-read-only (get-pet-record (pet-id uint))
  (ok (map-get? pet-records { pet-id: pet-id }))
)

;; Get dose record
(define-read-only (get-dose-record (dose-id uint))
  (ok (map-get? dose-records { dose-id: dose-id }))
)

;; Get reminder
(define-read-only (get-reminder (reminder-id uint))
  (ok (map-get? reminders { reminder-id: reminder-id }))
)

;; Get refill status
(define-read-only (get-refill-status (pet-id uint))
  (ok (map-get? refill-records { pet-id: pet-id }))
)

;; Get education record
(define-read-only (get-education-record (owner principal))
  (ok (map-get? education-records { owner: owner }))
)

;; Calculate compliance rate
(define-read-only (get-compliance-rate (pet-id uint))
  (let
    (
      (pet (unwrap! (map-get? pet-records { pet-id: pet-id }) err-not-found))
      (total (get total-doses pet))
      (missed (get missed-doses pet))
    )
    (if (is-eq total u0)
      (ok u100)
      (ok (/ (* (- total missed) u100) total))
    )
  )
)

;; Get practice statistics
(define-read-only (get-practice-statistics)
  (ok {
    total-pets: (var-get pet-counter),
    total-doses: (var-get dose-counter),
    total-reminders: (var-get reminder-counter),
    compliant-pets: (var-get total-compliant-pets),
    heartworm-cases: (var-get total-heartworm-cases)
  })
)

;; Check if pet is compliant
(define-read-only (is-pet-compliant (pet-id uint))
  (let
    (
      (pet (unwrap! (map-get? pet-records { pet-id: pet-id }) err-not-found))
    )
    (ok (is-eq (get compliance-status pet) status-compliant))
  )
)

