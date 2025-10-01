;; Care Coordinator Contract for Elderly Care Coordination
;; Manages patient-caregiver matching, care activity tracking, and token incentives

;; Define constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u4001))
(define-constant ERR_PATIENT_NOT_FOUND (err u4002))
(define-constant ERR_CAREGIVER_NOT_FOUND (err u4003))
(define-constant ERR_INVALID_CARE_PLAN (err u4004))
(define-constant ERR_EMERGENCY_ACTIVE (err u4005))
(define-constant ERR_MEDICATION_ERROR (err u4006))
(define-constant ERR_CARE_NOT_ASSIGNED (err u4007))
(define-constant ERR_INVALID_RATING (err u4008))
(define-constant ERR_INSUFFICIENT_FUNDS (err u4009))
(define-constant ERR_ACTIVITY_NOT_FOUND (err u4010))
(define-constant ERR_INVALID_TIMEFRAME (err u4011))
(define-constant ERR_FAMILY_ACCESS_DENIED (err u4012))

;; Define data variables
(define-data-var next-patient-id uint u1)
(define-data-var next-caregiver-id uint u1)
(define-data-var next-activity-id uint u1)
(define-data-var base-care-reward uint u50000) ;; 0.05 tokens per activity
(define-data-var emergency-bonus uint u500000) ;; 0.5 tokens for emergency response
(define-data-var total-patients uint u0)
(define-data-var total-caregivers uint u0)
(define-data-var total-care-activities uint u0)

;; Care types
(define-constant CARE_BASIC u1)
(define-constant CARE_MEDICAL u2)
(define-constant CARE_EMERGENCY u3)
(define-constant CARE_COMPANIONSHIP u4)

;; Caregiver types
(define-constant CAREGIVER_FAMILY u1)
(define-constant CAREGIVER_PROFESSIONAL u2)
(define-constant CAREGIVER_VOLUNTEER u3)

;; Patient profiles
(define-map patients
  uint ;; patient-id
  {
    owner: principal, ;; family member or guardian
    name: (string-ascii 100),
    age: uint,
    medical-conditions: (list 5 (string-ascii 100)),
    care-level: uint,
    location: (string-ascii 200),
    emergency-contact: principal,
    active: bool,
    registration-date: uint,
    total-care-hours: uint
  }
)

;; Caregiver profiles
(define-map caregivers
  uint ;; caregiver-id
  {
    provider: principal,
    name: (string-ascii 100),
    caregiver-type: uint,
    qualifications: (list 5 (string-ascii 100)),
    hourly-rate: uint,
    availability-hours: uint,
    rating: uint,
    total-patients-served: uint,
    total-earnings: uint,
    active: bool,
    registration-date: uint
  }
)

;; Care assignments
(define-map care-assignments
  { patient-id: uint, caregiver-id: uint }
  {
    assigned-date: uint,
    care-plan: (string-ascii 500),
    weekly-hours: uint,
    hourly-payment: uint,
    status: uint,
    family-approved: bool,
    total-hours-completed: uint
  }
)

;; Care activities
(define-map care-activities
  uint ;; activity-id
  {
    patient-id: uint,
    caregiver-id: uint,
    activity-type: uint,
    description: (string-ascii 300),
    duration-minutes: uint,
    completion-time: uint,
    quality-rating: uint,
    family-verified: bool,
    payment-amount: uint,
    emergency-response: bool
  }
)

;; Medication schedules
(define-map medication-schedules
  uint ;; patient-id
  {
    medications: (list 10 (string-ascii 100)),
    schedule-times: (list 10 uint), ;; Hours in day (0-23)
    dosages: (list 10 (string-ascii 50)),
    last-updated: uint,
    adherence-rate: uint
  }
)

;; Emergency alerts
(define-map emergency-alerts
  uint ;; alert-id
  {
    patient-id: uint,
    alert-type: (string-ascii 100),
    severity: uint,
    triggered-at: uint,
    responded-by: (optional principal),
    response-time: uint,
    resolved: bool,
    resolution-notes: (string-ascii 500)
  }
)

;; Family oversight
(define-map family-access
  { patient-id: uint, family-member: principal }
  {
    access-level: uint,
    granted-by: principal,
    granted-at: uint,
    can-approve-care: bool,
    can-view-activities: bool,
    can-manage-medications: bool
  }
)

;; Care quality ratings
(define-map care-ratings
  { patient-id: uint, caregiver-id: uint, date: uint }
  {
    overall-rating: uint,
    punctuality: uint,
    care-quality: uint,
    communication: uint,
    notes: (string-ascii 300),
    rated-by: principal
  }
)

;; Payment history
(define-map payment-records
  { caregiver-id: uint, patient-id: uint, date: uint }
  {
    hours-worked: uint,
    base-payment: uint,
    bonus-payment: uint,
    total-payment: uint,
    payment-date: uint,
    payment-status: uint
  }
)

;; Next alert ID counter
(define-data-var next-alert-id uint u1)

;; === PUBLIC FUNCTIONS ===

;; Register elderly patient
(define-public (register-patient (name (string-ascii 100)) (age uint) (medical-conditions (list 5 (string-ascii 100))) (care-level uint) (location (string-ascii 200)) (emergency-contact principal))
  (let
    (
      (patient-id (var-get next-patient-id))
    )
    (asserts! (> age u65) ERR_INVALID_CARE_PLAN) ;; Must be elderly
    (asserts! (and (>= care-level u1) (<= care-level u5)) ERR_INVALID_CARE_PLAN)
    
    ;; Create patient profile
    (map-set patients patient-id
      {
        owner: tx-sender,
        name: name,
        age: age,
        medical-conditions: medical-conditions,
        care-level: care-level,
        location: location,
        emergency-contact: emergency-contact,
        active: true,
        registration-date: block-height,
        total-care-hours: u0
      }
    )
    
    ;; Grant family access to patient owner
    (map-set family-access { patient-id: patient-id, family-member: tx-sender }
      {
        access-level: u5, ;; Full access
        granted-by: tx-sender,
        granted-at: block-height,
        can-approve-care: true,
        can-view-activities: true,
        can-manage-medications: true
      }
    )
    
    ;; Update counters
    (var-set next-patient-id (+ patient-id u1))
    (var-set total-patients (+ (var-get total-patients) u1))
    
    (ok patient-id)
  )
)

;; Register caregiver
(define-public (register-caregiver (name (string-ascii 100)) (caregiver-type uint) (qualifications (list 5 (string-ascii 100))) (hourly-rate uint) (availability-hours uint))
  (let
    (
      (caregiver-id (var-get next-caregiver-id))
    )
    (asserts! (and (>= caregiver-type u1) (<= caregiver-type u3)) ERR_INVALID_CARE_PLAN)
    (asserts! (> hourly-rate u0) ERR_INVALID_CARE_PLAN)
    
    ;; Create caregiver profile
    (map-set caregivers caregiver-id
      {
        provider: tx-sender,
        name: name,
        caregiver-type: caregiver-type,
        qualifications: qualifications,
        hourly-rate: hourly-rate,
        availability-hours: availability-hours,
        rating: u100, ;; Start with 100/100 rating
        total-patients-served: u0,
        total-earnings: u0,
        active: true,
        registration-date: block-height
      }
    )
    
    ;; Update counters
    (var-set next-caregiver-id (+ caregiver-id u1))
    (var-set total-caregivers (+ (var-get total-caregivers) u1))
    
    (ok caregiver-id)
  )
)

;; Assign caregiver to patient
(define-public (assign-care (patient-id uint) (caregiver-id uint) (care-plan (string-ascii 500)) (weekly-hours uint) (hourly-payment uint))
  (let
    (
      (patient-data (unwrap! (map-get? patients patient-id) ERR_PATIENT_NOT_FOUND))
      (caregiver-data (unwrap! (map-get? caregivers caregiver-id) ERR_CAREGIVER_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner patient-data)) ERR_NOT_AUTHORIZED)
    (asserts! (get active patient-data) ERR_PATIENT_NOT_FOUND)
    (asserts! (get active caregiver-data) ERR_CAREGIVER_NOT_FOUND)
    
    ;; Create care assignment
    (map-set care-assignments { patient-id: patient-id, caregiver-id: caregiver-id }
      {
        assigned-date: block-height,
        care-plan: care-plan,
        weekly-hours: weekly-hours,
        hourly-payment: hourly-payment,
        status: u1, ;; Active
        family-approved: true,
        total-hours-completed: u0
      }
    )
    
    ;; Update caregiver stats
    (map-set caregivers caregiver-id
      (merge caregiver-data {
        total-patients-served: (+ (get total-patients-served caregiver-data) u1)
      })
    )
    
    (ok true)
  )
)

;; Log care activity
(define-public (log-care-activity (patient-id uint) (caregiver-id uint) (activity-type uint) (description (string-ascii 300)) (duration-minutes uint) (emergency-response bool))
  (let
    (
      (activity-id (var-get next-activity-id))
      (assignment (unwrap! (map-get? care-assignments { patient-id: patient-id, caregiver-id: caregiver-id }) ERR_CARE_NOT_ASSIGNED))
      (caregiver-data (unwrap! (map-get? caregivers caregiver-id) ERR_CAREGIVER_NOT_FOUND))
      (base-payment (var-get base-care-reward))
      (emergency-payment (if emergency-response (var-get emergency-bonus) u0))
      (total-payment (+ base-payment emergency-payment))
    )
    (asserts! (is-eq tx-sender (get provider caregiver-data)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status assignment) u1) ERR_CARE_NOT_ASSIGNED)
    
    ;; Log the activity
    (map-set care-activities activity-id
      {
        patient-id: patient-id,
        caregiver-id: caregiver-id,
        activity-type: activity-type,
        description: description,
        duration-minutes: duration-minutes,
        completion-time: block-height,
        quality-rating: u0, ;; To be rated later
        family-verified: false,
        payment-amount: total-payment,
        emergency-response: emergency-response
      }
    )
    
    ;; Pay caregiver
    (try! (as-contract (stx-transfer? total-payment tx-sender (get provider caregiver-data))))
    
    ;; Update caregiver earnings
    (map-set caregivers caregiver-id
      (merge caregiver-data {
        total-earnings: (+ (get total-earnings caregiver-data) total-payment)
      })
    )
    
    ;; Update assignment hours
    (map-set care-assignments { patient-id: patient-id, caregiver-id: caregiver-id }
      (merge assignment {
        total-hours-completed: (+ (get total-hours-completed assignment) (/ duration-minutes u60))
      })
    )
    
    ;; Update counters
    (var-set next-activity-id (+ activity-id u1))
    (var-set total-care-activities (+ (var-get total-care-activities) u1))
    
    (ok activity-id)
  )
)

;; Set medication schedule
(define-public (set-medication-schedule (patient-id uint) (medications (list 10 (string-ascii 100))) (schedule-times (list 10 uint)) (dosages (list 10 (string-ascii 50))))
  (let
    (
      (patient-data (unwrap! (map-get? patients patient-id) ERR_PATIENT_NOT_FOUND))
      (family-access-data (map-get? family-access { patient-id: patient-id, family-member: tx-sender }))
    )
    (asserts! (or (is-eq tx-sender (get owner patient-data))
                  (and (is-some family-access-data) (get can-manage-medications (unwrap! family-access-data ERR_FAMILY_ACCESS_DENIED))))
              ERR_NOT_AUTHORIZED)
    
    ;; Set medication schedule
    (map-set medication-schedules patient-id
      {
        medications: medications,
        schedule-times: schedule-times,
        dosages: dosages,
        last-updated: block-height,
        adherence-rate: u100
      }
    )
    
    (ok true)
  )
)

;; Trigger emergency alert
(define-public (trigger-emergency (patient-id uint) (alert-type (string-ascii 100)) (severity uint))
  (let
    (
      (alert-id (var-get next-alert-id))
      (patient-data (unwrap! (map-get? patients patient-id) ERR_PATIENT_NOT_FOUND))
    )
    ;; Anyone can trigger emergency for a patient
    
    ;; Create emergency alert
    (map-set emergency-alerts alert-id
      {
        patient-id: patient-id,
        alert-type: alert-type,
        severity: severity,
        triggered-at: block-height,
        responded-by: none,
        response-time: u0,
        resolved: false,
        resolution-notes: ""
      }
    )
    
    ;; Update counter
    (var-set next-alert-id (+ alert-id u1))
    
    (ok alert-id)
  )
)

;; Respond to emergency
(define-public (respond-to-emergency (alert-id uint) (resolution-notes (string-ascii 500)))
  (let
    (
      (alert-data (unwrap! (map-get? emergency-alerts alert-id) ERR_ACTIVITY_NOT_FOUND))
      (response-time (- block-height (get triggered-at alert-data)))
    )
    ;; Update emergency alert
    (map-set emergency-alerts alert-id
      (merge alert-data {
        responded-by: (some tx-sender),
        response-time: response-time,
        resolved: true,
        resolution-notes: resolution-notes
      })
    )
    
    ;; Pay emergency response bonus
    (try! (as-contract (stx-transfer? (var-get emergency-bonus) tx-sender tx-sender)))
    
    (ok true)
  )
)

;; Grant family access
(define-public (grant-family-access (patient-id uint) (family-member principal) (access-level uint) (can-approve bool) (can-view bool) (can-manage-meds bool))
  (let
    (
      (patient-data (unwrap! (map-get? patients patient-id) ERR_PATIENT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner patient-data)) ERR_NOT_AUTHORIZED)
    
    (map-set family-access { patient-id: patient-id, family-member: family-member }
      {
        access-level: access-level,
        granted-by: tx-sender,
        granted-at: block-height,
        can-approve-care: can-approve,
        can-view-activities: can-view,
        can-manage-medications: can-manage-meds
      }
    )
    
    (ok true)
  )
)

;; Rate caregiver performance
(define-public (rate-caregiver (patient-id uint) (caregiver-id uint) (overall-rating uint) (punctuality uint) (care-quality uint) (communication uint) (notes (string-ascii 300)))
  (let
    (
      (patient-data (unwrap! (map-get? patients patient-id) ERR_PATIENT_NOT_FOUND))
      (family-access-data (map-get? family-access { patient-id: patient-id, family-member: tx-sender }))
      (caregiver-data (unwrap! (map-get? caregivers caregiver-id) ERR_CAREGIVER_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get owner patient-data))
                  (and (is-some family-access-data) (get can-approve-care (unwrap! family-access-data ERR_FAMILY_ACCESS_DENIED))))
              ERR_NOT_AUTHORIZED)
    (asserts! (and (<= overall-rating u100) (<= punctuality u100) (<= care-quality u100) (<= communication u100)) ERR_INVALID_RATING)
    
    ;; Store rating
    (map-set care-ratings { patient-id: patient-id, caregiver-id: caregiver-id, date: block-height }
      {
        overall-rating: overall-rating,
        punctuality: punctuality,
        care-quality: care-quality,
        communication: communication,
        notes: notes,
        rated-by: tx-sender
      }
    )
    
    ;; Update caregiver rating (simple average)
    (let
      (
        (current-rating (get rating caregiver-data))
        (new-rating (/ (+ current-rating overall-rating) u2))
      )
      (map-set caregivers caregiver-id
        (merge caregiver-data {
          rating: new-rating
        })
      )
    )
    
    (ok true)
  )
)

;; === READ-ONLY FUNCTIONS ===

(define-read-only (get-patient-info (patient-id uint))
  (map-get? patients patient-id)
)

(define-read-only (get-caregiver-info (caregiver-id uint))
  (map-get? caregivers caregiver-id)
)

(define-read-only (get-care-assignment (patient-id uint) (caregiver-id uint))
  (map-get? care-assignments { patient-id: patient-id, caregiver-id: caregiver-id })
)

(define-read-only (get-care-activity (activity-id uint))
  (map-get? care-activities activity-id)
)

(define-read-only (get-medication-schedule (patient-id uint))
  (map-get? medication-schedules patient-id)
)

(define-read-only (get-emergency-alert (alert-id uint))
  (map-get? emergency-alerts alert-id)
)

(define-read-only (get-family-access (patient-id uint) (family-member principal))
  (map-get? family-access { patient-id: patient-id, family-member: family-member })
)

(define-read-only (get-care-rating (patient-id uint) (caregiver-id uint) (date uint))
  (map-get? care-ratings { patient-id: patient-id, caregiver-id: caregiver-id, date: date })
)

(define-read-only (get-platform-stats)
  {
    total-patients: (var-get total-patients),
    total-caregivers: (var-get total-caregivers),
    total-care-activities: (var-get total-care-activities),
    base-care-reward: (var-get base-care-reward),
    emergency-bonus: (var-get emergency-bonus)
  }
)

;; === ADMIN FUNCTIONS ===

(define-public (update-reward-parameters (base-reward uint) (emergency-bonus-amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set base-care-reward base-reward)
    (var-set emergency-bonus emergency-bonus-amount)
    (ok true)
  )
)

(define-public (fund-contract (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (ok true)
  )
)


;; title: care-coordinator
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

