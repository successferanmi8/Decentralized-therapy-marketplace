;; Mental Health Scheduler - Therapy marketplace with insurance integration

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u103))
(define-constant err-already-booked (err u104))
(define-constant err-invalid-session (err u105))

(define-data-var next-therapist-id uint u0)
(define-data-var next-patient-id uint u0)
(define-data-var next-session-id uint u0)
(define-data-var next-claim-id uint u0)

(define-map therapists uint
  { address: principal, name: (string-ascii 100), specialty: (string-ascii 50),
    license-number: (string-ascii 50), is-verified: bool, session-count: uint,
    rate-per-session: uint, availability-slots: uint })

(define-map therapist-addresses principal uint)

(define-map patients uint
  { address: principal, insurance-provider: (string-ascii 100),
    policy-number: (string-ascii 50), registered-at: uint })

(define-map patient-addresses principal uint)

(define-map sessions uint
  { therapist-id: uint, patient-id: uint, scheduled-time: uint,
    duration-minutes: uint, status: uint, payment-amount: uint,
    insurance-covered: bool, session-notes-hash: (optional (buff 32)) })

(define-map insurance-claims uint
  { session-id: uint, claim-amount: uint, provider: (string-ascii 100),
    status: uint, submitted-at: uint, processed-at: (optional uint) })

;; Register therapist
(define-public (register-therapist (name (string-ascii 100)) (specialty (string-ascii 50))
    (license (string-ascii 50)) (rate uint))
  (let ((id (var-get next-therapist-id)))
    (asserts! (is-none (map-get? therapist-addresses tx-sender)) (err u106))
    (map-set therapists id
      { address: tx-sender, name: name, specialty: specialty,
        license-number: license, is-verified: false, session-count: u0,
        rate-per-session: rate, availability-slots: u10 })
    (map-set therapist-addresses tx-sender id)
    (var-set next-therapist-id (+ id u1))
    (ok id)))

;; Verify therapist
(define-public (verify-therapist (therapist-id uint))
  (let ((therapist (unwrap! (map-get? therapists therapist-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set therapists therapist-id (merge therapist { is-verified: true })))))

;; Register patient
(define-public (register-patient (insurance-provider (string-ascii 100)) (policy (string-ascii 50)))
  (let ((id (var-get next-patient-id)))
    (asserts! (is-none (map-get? patient-addresses tx-sender)) (err u106))
    (map-set patients id
      { address: tx-sender, insurance-provider: insurance-provider,
        policy-number: policy, registered-at: burn-block-height })
    (map-set patient-addresses tx-sender id)
    (var-set next-patient-id (+ id u1))
    (ok id)))

;; Book session
(define-public (book-session (therapist-id uint) (scheduled-time uint) (duration uint))
  (let ((patient-id (unwrap! (map-get? patient-addresses tx-sender) err-not-found))
        (therapist (unwrap! (map-get? therapists therapist-id) err-not-found))
        (session-id (var-get next-session-id)))
    (asserts! (get is-verified therapist) err-not-authorized)
    (map-set sessions session-id
      { therapist-id: therapist-id, patient-id: patient-id,
        scheduled-time: scheduled-time, duration-minutes: duration,
        status: u1, payment-amount: (get rate-per-session therapist),
        insurance-covered: false, session-notes-hash: none })
    (map-set therapists therapist-id
      (merge therapist { session-count: (+ (get session-count therapist) u1) }))
    (var-set next-session-id (+ session-id u1))
    (ok session-id)))

;; Submit insurance claim
(define-public (submit-claim (session-id uint))
  (let ((session (unwrap! (map-get? sessions session-id) err-not-found))
        (patient-id (unwrap! (map-get? patient-addresses tx-sender) err-not-found))
        (patient (unwrap! (map-get? patients patient-id) err-not-found))
        (claim-id (var-get next-claim-id)))
    (asserts! (is-eq (get patient-id session) patient-id) err-not-authorized)
    (map-set insurance-claims claim-id
      { session-id: session-id, claim-amount: (get payment-amount session),
        provider: (get insurance-provider patient), status: u1,
        submitted-at: burn-block-height, processed-at: none })
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)))

;; Process claim (owner/insurance)
(define-public (process-claim (claim-id uint) (approved bool))
  (let ((claim (unwrap! (map-get? insurance-claims claim-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set insurance-claims claim-id
      (merge claim { status: (if approved u2 u3),
        processed-at: (some burn-block-height) })))))

;; Complete session
(define-public (complete-session (session-id uint) (notes-hash (buff 32)))
  (let ((session (unwrap! (map-get? sessions session-id) err-not-found))
        (therapist-id (unwrap! (map-get? therapist-addresses tx-sender) err-not-found)))
    (asserts! (is-eq (get therapist-id session) therapist-id) err-not-authorized)
    (ok (map-set sessions session-id
      (merge session { status: u2, session-notes-hash: (some notes-hash) })))))

;; Read-only functions
(define-read-only (get-therapist (id uint)) (map-get? therapists id))
(define-read-only (get-patient (id uint)) (map-get? patients id))
(define-read-only (get-session (id uint)) (map-get? sessions id))
(define-read-only (get-claim (id uint)) (map-get? insurance-claims id))
(define-read-only (get-therapist-by-address (addr principal))
  (match (map-get? therapist-addresses addr) t-id (map-get? therapists t-id) none))
(define-read-only (get-patient-by-address (addr principal))
  (match (map-get? patient-addresses addr) p-id (map-get? patients p-id) none))

;; title: mental-health-scheduler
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

