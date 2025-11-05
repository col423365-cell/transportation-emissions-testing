(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-result (err u104))

(define-map testing-providers principal
  {
    provider-name: (string-ascii 100),
    certified: bool,
    total-tests: uint,
    active: bool
  }
)

(define-map test-appointments uint
  {
    vehicle-owner: principal,
    provider: principal,
    vehicle-id: (string-ascii 50),
    scheduled-block: uint,
    completed: bool
  }
)

(define-map test-results uint
  {
    appointment-id: uint,
    co-level: uint,
    nox-level: uint,
    passed: bool,
    test-block: uint,
    certification-issued: bool
  }
)

(define-data-var appointment-nonce uint u0)
(define-data-var result-nonce uint u0)

(define-read-only (get-provider (provider principal))
  (map-get? testing-providers provider)
)

(define-read-only (get-appointment (appointment-id uint))
  (map-get? test-appointments appointment-id)
)

(define-read-only (get-test-result (result-id uint))
  (map-get? test-results result-id)
)

(define-public (register-provider (provider-name (string-ascii 100)) (certified bool))
  (let ((provider tx-sender))
    (asserts! (is-none (map-get? testing-providers provider)) err-already-exists)
    (ok (map-set testing-providers provider
      {
        provider-name: provider-name,
        certified: certified,
        total-tests: u0,
        active: true
      }
    ))
  )
)

(define-public (schedule-test (provider principal) (vehicle-id (string-ascii 50)) (scheduled-block uint))
  (let
    (
      (vehicle-owner tx-sender)
      (appointment-id (+ (var-get appointment-nonce) u1))
      (provider-data (unwrap! (map-get? testing-providers provider) err-not-found))
    )
    (asserts! (and (get active provider-data) (get certified provider-data)) err-unauthorized)
    (map-set test-appointments appointment-id
      {
        vehicle-owner: vehicle-owner,
        provider: provider,
        vehicle-id: vehicle-id,
        scheduled-block: scheduled-block,
        completed: false
      }
    )
    (var-set appointment-nonce appointment-id)
    (ok appointment-id)
  )
)

(define-public (submit-test-result (appointment-id uint) (co-level uint) (nox-level uint) (passed bool))
  (let
    (
      (appointment (unwrap! (map-get? test-appointments appointment-id) err-not-found))
      (provider-data (unwrap! (map-get? testing-providers (get provider appointment)) err-not-found))
      (result-id (+ (var-get result-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get provider appointment)) err-unauthorized)
    (asserts! (not (get completed appointment)) err-invalid-result)
    (map-set test-results result-id
      {
        appointment-id: appointment-id,
        co-level: co-level,
        nox-level: nox-level,
        passed: passed,
        test-block: stacks-block-height,
        certification-issued: false
      }
    )
    (map-set test-appointments appointment-id
      (merge appointment { completed: true })
    )
    (map-set testing-providers (get provider appointment)
      (merge provider-data {
        total-tests: (+ (get total-tests provider-data) u1)
      })
    )
    (var-set result-nonce result-id)
    (ok result-id)
  )
)

(define-public (issue-certification (result-id uint))
  (let
    (
      (result (unwrap! (map-get? test-results result-id) err-not-found))
      (appointment (unwrap! (map-get? test-appointments (get appointment-id result)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get provider appointment)) err-unauthorized)
    (asserts! (get passed result) err-invalid-result)
    (ok (map-set test-results result-id
      (merge result { certification-issued: true })
    ))
  )
)

(define-public (update-provider-status (certified bool) (active bool))
  (let
    (
      (provider tx-sender)
      (provider-data (unwrap! (map-get? testing-providers provider) err-not-found))
    )
    (ok (map-set testing-providers provider
      (merge provider-data {
        certified: certified,
        active: active
      })
    ))
  )
)

