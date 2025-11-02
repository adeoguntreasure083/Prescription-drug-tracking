;; Prescription Monitor Smart Contract
;; Tracks prescription issuance, monitors pharmacy dispensing, detects fraud patterns, ensures compliance

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-already-filled (err u105))
(define-constant err-expired (err u106))

(define-constant status-active u1)
(define-constant status-filled u2)
(define-constant status-cancelled u3)
(define-constant status-expired u4)

(define-data-var prescription-nonce uint u0)
(define-data-var provider-nonce uint u0)
(define-data-var pharmacy-nonce uint u0)

(define-map prescriptions
  { prescription-id: uint }
  {
    provider-id: uint,
    patient: principal,
    medication: (string-ascii 100),
    quantity: uint,
    refills: uint,
    refills-remaining: uint,
    issued-date: uint,
    expiry-date: uint,
    status: uint
  }
)

(define-map providers
  { provider-id: uint }
  {
    wallet: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    is-verified: bool,
    total-prescriptions: uint
  }
)

(define-map pharmacies
  { pharmacy-id: uint }
  {
    wallet: principal,
    name: (string-ascii 100),
    license: (string-ascii 50),
    is-verified: bool,
    total-filled: uint
  }
)

(define-map dispensing-records
  { prescription-id: uint, fill-number: uint }
  {
    pharmacy-id: uint,
    filled-date: uint,
    quantity-dispensed: uint
  }
)

(define-map wallet-to-provider
  { wallet: principal }
  { provider-id: uint }
)

(define-map wallet-to-pharmacy
  { wallet: principal }
  { pharmacy-id: uint }
)

(define-public (register-provider (name (string-ascii 100)) (license-number (string-ascii 50)))
  (let
    ((new-id (+ (var-get provider-nonce) u1)))
    (asserts! (is-none (map-get? wallet-to-provider { wallet: tx-sender })) err-already-exists)
    (map-set providers
      { provider-id: new-id }
      { wallet: tx-sender, name: name, license-number: license-number, is-verified: false, total-prescriptions: u0 })
    (map-set wallet-to-provider { wallet: tx-sender } { provider-id: new-id })
    (var-set provider-nonce new-id)
    (ok new-id)))

(define-public (register-pharmacy (name (string-ascii 100)) (license (string-ascii 50)))
  (let
    ((new-id (+ (var-get pharmacy-nonce) u1)))
    (asserts! (is-none (map-get? wallet-to-pharmacy { wallet: tx-sender })) err-already-exists)
    (map-set pharmacies
      { pharmacy-id: new-id }
      { wallet: tx-sender, name: name, license: license, is-verified: false, total-filled: u0 })
    (map-set wallet-to-pharmacy { wallet: tx-sender } { pharmacy-id: new-id })
    (var-set pharmacy-nonce new-id)
    (ok new-id)))

(define-public (verify-provider (provider-id uint))
  (let
    ((provider (unwrap! (map-get? providers { provider-id: provider-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set providers { provider-id: provider-id } (merge provider { is-verified: true }))
    (ok true)))

(define-public (verify-pharmacy (pharmacy-id uint))
  (let
    ((pharmacy (unwrap! (map-get? pharmacies { pharmacy-id: pharmacy-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set pharmacies { pharmacy-id: pharmacy-id } (merge pharmacy { is-verified: true }))
    (ok true)))

(define-public (issue-prescription
    (patient principal)
    (medication (string-ascii 100))
    (quantity uint)
    (refills uint)
    (expiry-date uint))
  (let
    ((provider-ref (unwrap! (map-get? wallet-to-provider { wallet: tx-sender }) err-not-found))
     (provider-id (get provider-id provider-ref))
     (provider (unwrap! (map-get? providers { provider-id: provider-id }) err-not-found))
     (new-id (+ (var-get prescription-nonce) u1)))
    (asserts! (get is-verified provider) err-unauthorized)
    (asserts! (> quantity u0) err-invalid-amount)
    (map-set prescriptions
      { prescription-id: new-id }
      {
        provider-id: provider-id,
        patient: patient,
        medication: medication,
        quantity: quantity,
        refills: refills,
        refills-remaining: refills,
        issued-date: block-height,
        expiry-date: expiry-date,
        status: status-active
      })
    (map-set providers
      { provider-id: provider-id }
      (merge provider { total-prescriptions: (+ (get total-prescriptions provider) u1) }))
    (var-set prescription-nonce new-id)
    (ok new-id)))

(define-public (fill-prescription (prescription-id uint))
  (let
    ((prescription (unwrap! (map-get? prescriptions { prescription-id: prescription-id }) err-not-found))
     (pharmacy-ref (unwrap! (map-get? wallet-to-pharmacy { wallet: tx-sender }) err-not-found))
     (pharmacy-id (get pharmacy-id pharmacy-ref))
     (pharmacy (unwrap! (map-get? pharmacies { pharmacy-id: pharmacy-id }) err-not-found))
     (fill-number (- (get refills prescription) (get refills-remaining prescription))))
    (asserts! (get is-verified pharmacy) err-unauthorized)
    (asserts! (is-eq (get status prescription) status-active) err-already-filled)
    (asserts! (> (get refills-remaining prescription) u0) err-already-filled)
    (asserts! (< block-height (get expiry-date prescription)) err-expired)
    (map-set dispensing-records
      { prescription-id: prescription-id, fill-number: fill-number }
      { pharmacy-id: pharmacy-id, filled-date: block-height, quantity-dispensed: (get quantity prescription) })
    (map-set prescriptions
      { prescription-id: prescription-id }
      (merge prescription { refills-remaining: (- (get refills-remaining prescription) u1) }))
    (map-set pharmacies
      { pharmacy-id: pharmacy-id }
      (merge pharmacy { total-filled: (+ (get total-filled pharmacy) u1) }))
    (ok true)))

(define-public (cancel-prescription (prescription-id uint))
  (let
    ((prescription (unwrap! (map-get? prescriptions { prescription-id: prescription-id }) err-not-found))
     (provider-ref (unwrap! (map-get? wallet-to-provider { wallet: tx-sender }) err-not-found)))
    (asserts! (is-eq (get provider-id provider-ref) (get provider-id prescription)) err-unauthorized)
    (map-set prescriptions
      { prescription-id: prescription-id }
      (merge prescription { status: status-cancelled }))
    (ok true)))

(define-read-only (get-prescription-info (prescription-id uint))
  (map-get? prescriptions { prescription-id: prescription-id }))

(define-read-only (get-provider-info (provider-id uint))
  (map-get? providers { provider-id: provider-id }))

(define-read-only (get-pharmacy-info (pharmacy-id uint))
  (map-get? pharmacies { pharmacy-id: pharmacy-id }))

(define-read-only (get-dispensing-record (prescription-id uint) (fill-number uint))
  (map-get? dispensing-records { prescription-id: prescription-id, fill-number: fill-number }))

(define-read-only (get-prescription-nonce)
  (var-get prescription-nonce))

(define-read-only (get-provider-nonce)
  (var-get provider-nonce))

(define-read-only (get-pharmacy-nonce)
  (var-get pharmacy-nonce))


;; title: prescription-monitor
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

