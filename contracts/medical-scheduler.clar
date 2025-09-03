;; Medical Appointment Scheduling System
;; A comprehensive multi-provider booking system with insurance verification,
;; specialist referrals, and wait list management for healthcare networks.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-input (err u102))
(define-constant err-appointment-exists (err u103))
(define-constant err-slot-unavailable (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-insurance-invalid (err u106))
(define-constant err-waitlist-full (err u107))

;; Data Variables
(define-data-var next-appointment-id uint u1)
(define-data-var next-provider-id uint u1)
(define-data-var next-patient-id uint u1)
(define-data-var next-waitlist-id uint u1)

;; Data Maps
(define-map providers 
  { provider-id: uint }
  { 
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    location: (string-ascii 100),
    max-daily-appointments: uint,
    accepts-insurance: bool,
    active: bool,
    owner: principal
  }
)

(define-map patients
  { patient-id: uint }
  {
    name: (string-ascii 100),
    insurance-provider: (optional (string-ascii 50)),
    insurance-id: (optional (string-ascii 50)),
    phone: (string-ascii 20),
    owner: principal
  }
)

(define-map appointments
  { appointment-id: uint }
  {
    provider-id: uint,
    patient-id: uint,
    appointment-date: uint,
    appointment-time: uint,
    duration-minutes: uint,
    status: (string-ascii 20),
    insurance-verified: bool,
    referral-required: bool,
    referring-provider: (optional uint),
    notes: (optional (string-ascii 500))
  }
)

(define-map provider-schedule
  { provider-id: uint, date: uint, time-slot: uint }
  { available: bool, appointment-id: (optional uint) }
)

(define-map waitlist
  { waitlist-id: uint }
  {
    patient-id: uint,
    provider-id: uint,
    preferred-date: (optional uint),
    priority: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map insurance-networks
  { provider-id: uint, insurance-name: (string-ascii 50) }
  { accepted: bool, co-pay: uint }
)

;; Public Functions

;; Register a new healthcare provider
(define-public (register-provider (name (string-ascii 100)) 
                                 (specialty (string-ascii 50))
                                 (location (string-ascii 100))
                                 (max-appointments uint))
  (let ((provider-id (var-get next-provider-id)))
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len specialty) u0) err-invalid-input)
    (asserts! (> max-appointments u0) err-invalid-input)
    
    (map-set providers
      { provider-id: provider-id }
      {
        name: name,
        specialty: specialty,
        location: location,
        max-daily-appointments: max-appointments,
        accepts-insurance: true,
        active: true,
        owner: tx-sender
      }
    )
    
    (var-set next-provider-id (+ provider-id u1))
    (ok provider-id)
  )
)

;; Register a new patient
(define-public (register-patient (name (string-ascii 100))
                                (insurance-provider (optional (string-ascii 50)))
                                (insurance-id (optional (string-ascii 50)))
                                (phone (string-ascii 20)))
  (let ((patient-id (var-get next-patient-id)))
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len phone) u0) err-invalid-input)
    
    (map-set patients
      { patient-id: patient-id }
      {
        name: name,
        insurance-provider: insurance-provider,
        insurance-id: insurance-id,
        phone: phone,
        owner: tx-sender
      }
    )
    
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)
  )
)

;; Book an appointment
(define-public (book-appointment (provider-id uint)
                                (patient-id uint)
                                (appointment-date uint)
                                (appointment-time uint)
                                (duration-minutes uint)
                                (referral-provider (optional uint)))
  (let ((appointment-id (var-get next-appointment-id))
        (provider (unwrap! (map-get? providers { provider-id: provider-id }) err-not-found))
        (patient (unwrap! (map-get? patients { patient-id: patient-id }) err-not-found)))
    
    ;; Verify patient ownership
    (asserts! (is-eq tx-sender (get owner patient)) err-unauthorized)
    
    ;; Check if provider is active
    (asserts! (get active provider) err-not-found)
    
    ;; Check if time slot is available
    (let ((slot (map-get? provider-schedule { provider-id: provider-id, date: appointment-date, time-slot: appointment-time })))
      (asserts! (match slot
        some-slot (get available some-slot)
        true  ;; Slot doesn't exist, so it's available
      ) err-slot-unavailable)
    )
    
    ;; Verify insurance if patient has it
    (let ((insurance-valid (match (get insurance-provider patient)
      provider-name (verify-insurance provider-id provider-name)
      true  ;; No insurance, always valid
    )))
      (asserts! insurance-valid err-insurance-invalid)
      
      ;; Create appointment
      (map-set appointments
        { appointment-id: appointment-id }
        {
          provider-id: provider-id,
          patient-id: patient-id,
          appointment-date: appointment-date,
          appointment-time: appointment-time,
          duration-minutes: duration-minutes,
          status: "scheduled",
          insurance-verified: insurance-valid,
          referral-required: (is-some referral-provider),
          referring-provider: referral-provider,
          notes: none
        }
      )
      
      ;; Mark slot as unavailable
      (map-set provider-schedule
        { provider-id: provider-id, date: appointment-date, time-slot: appointment-time }
        { available: false, appointment-id: (some appointment-id) }
      )
      
      (var-set next-appointment-id (+ appointment-id u1))
      (ok appointment-id)
    )
  )
)

;; Join waitlist for a provider
(define-public (join-waitlist (provider-id uint)
                             (patient-id uint)
                             (preferred-date (optional uint))
                             (priority uint))
  (let ((waitlist-id (var-get next-waitlist-id))
        (provider (unwrap! (map-get? providers { provider-id: provider-id }) err-not-found))
        (patient (unwrap! (map-get? patients { patient-id: patient-id }) err-not-found)))
    
    ;; Verify patient ownership
    (asserts! (is-eq tx-sender (get owner patient)) err-unauthorized)
    
    ;; Check if provider is active
    (asserts! (get active provider) err-not-found)
    
    (map-set waitlist
      { waitlist-id: waitlist-id }
      {
        patient-id: patient-id,
        provider-id: provider-id,
        preferred-date: preferred-date,
        priority: priority,
        created-at: stacks-block-height,
        status: "waiting"
      }
    )
    
    (var-set next-waitlist-id (+ waitlist-id u1))
    (ok waitlist-id)
  )
)

;; Cancel appointment
(define-public (cancel-appointment (appointment-id uint))
  (let ((appointment (unwrap! (map-get? appointments { appointment-id: appointment-id }) err-not-found))
        (patient (unwrap! (map-get? patients { patient-id: (get patient-id appointment) }) err-not-found)))
    
    ;; Verify patient ownership
    (asserts! (is-eq tx-sender (get owner patient)) err-unauthorized)
    
    ;; Update appointment status
    (map-set appointments
      { appointment-id: appointment-id }
      (merge appointment { status: "cancelled" })
    )
    
    ;; Free up the time slot
    (map-set provider-schedule
      { 
        provider-id: (get provider-id appointment),
        date: (get appointment-date appointment),
        time-slot: (get appointment-time appointment)
      }
      { available: true, appointment-id: none }
    )
    
    (ok true)
  )
)

;; Add insurance network acceptance for provider
(define-public (add-insurance-network (provider-id uint)
                                     (insurance-name (string-ascii 50))
                                     (co-pay uint))
  (let ((provider (unwrap! (map-get? providers { provider-id: provider-id }) err-not-found)))
    ;; Only provider owner can add insurance networks
    (asserts! (is-eq tx-sender (get owner provider)) err-unauthorized)
    
    (map-set insurance-networks
      { provider-id: provider-id, insurance-name: insurance-name }
      { accepted: true, co-pay: co-pay }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get provider details
(define-read-only (get-provider (provider-id uint))
  (map-get? providers { provider-id: provider-id })
)

;; Get patient details
(define-read-only (get-patient (patient-id uint))
  (map-get? patients { patient-id: patient-id })
)

;; Get appointment details
(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments { appointment-id: appointment-id })
)

;; Check if time slot is available
(define-read-only (is-slot-available (provider-id uint) (date uint) (time-slot uint))
  (match (map-get? provider-schedule { provider-id: provider-id, date: date, time-slot: time-slot })
    some-slot (get available some-slot)
    true  ;; Slot doesn't exist, so it's available
  )
)

;; Get waitlist entry
(define-read-only (get-waitlist-entry (waitlist-id uint))
  (map-get? waitlist { waitlist-id: waitlist-id })
)

;; Check insurance acceptance
(define-read-only (check-insurance-acceptance (provider-id uint) (insurance-name (string-ascii 50)))
  (map-get? insurance-networks { provider-id: provider-id, insurance-name: insurance-name })
)

;; Private Functions

;; Verify insurance coverage
(define-private (verify-insurance (provider-id uint) (insurance-name (string-ascii 50)))
  (match (map-get? insurance-networks { provider-id: provider-id, insurance-name: insurance-name })
    some-network (get accepted some-network)
    false  ;; Insurance not found in network
  )
)

