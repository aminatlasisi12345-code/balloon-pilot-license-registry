;; title: balloon_pilot_license_registry
;; version: 1.0.0
;; summary: Smart contract for Balloon Pilot License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u401)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-pilots uint u0)

(define-map pilots
  { pilot-id: principal }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    issued-at: uint,
    expires-at: uint,
    flight-hours: uint,
    altitude-rating: uint,
    active: bool
  }
)

(define-map license-numbers
  { license-num: (string-ascii 50) }
  { pilot-id: principal }
)

(define-map flight-records
  { record-id: uint }
  {
    pilot-id: principal,
    flight-date: uint,
    duration-minutes: uint,
    altitude-reached: uint
  }
)

(define-data-var flight-record-counter uint u0)

(define-public (issue-license (pilot-id principal) (name (string-ascii 100)) (license-number (string-ascii 50)) (validity-blocks uint) (altitude-rating uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? license-numbers { license-num: license-number })) (err ERR-ALREADY-EXISTS))
    (map-set pilots
      { pilot-id: pilot-id }
      {
        name: name,
        license-number: license-number,
        issued-at: burn-block-height,
        expires-at: (+ burn-block-height validity-blocks),
        flight-hours: u0,
        altitude-rating: altitude-rating,
        active: true
      }
    )
    (map-set license-numbers
      { license-num: license-number }
      { pilot-id: pilot-id }
    )
    (var-set total-pilots (+ (var-get total-pilots) u1))
    (ok true)
  )
)

(define-public (record-flight (pilot-id principal) (duration-minutes uint) (altitude-reached uint))
  (begin
    (asserts! (is-eq tx-sender pilot-id) (err ERR-UNAUTHORIZED))
    (let ((pilot (map-get? pilots { pilot-id: pilot-id })))
      (asserts! (is-some pilot) (err ERR-NOT-FOUND))
      (asserts! (get active (unwrap-panic pilot)) (err ERR-INVALID-LICENSE))
      (asserts! (< burn-block-height (get expires-at (unwrap-panic pilot))) (err ERR-EXPIRED))
      (let ((record-id (var-get flight-record-counter)))
        (map-set flight-records
          { record-id: record-id }
          {
            pilot-id: pilot-id,
            flight-date: burn-block-height,
            duration-minutes: duration-minutes,
            altitude-reached: altitude-reached
          }
        )
        (var-set flight-record-counter (+ record-id u1))
        (ok record-id)
      )
    )
  )
)

(define-public (renew-license (pilot-id principal) (validity-blocks uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (let ((pilot (map-get? pilots { pilot-id: pilot-id })))
      (asserts! (is-some pilot) (err ERR-NOT-FOUND))
      (map-set pilots
        { pilot-id: pilot-id }
        (merge (unwrap-panic pilot) { expires-at: (+ burn-block-height validity-blocks), active: true })
      )
      (ok true)
    )
  )
)

(define-public (deactivate-license (pilot-id principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (let ((pilot (map-get? pilots { pilot-id: pilot-id })))
      (asserts! (is-some pilot) (err ERR-NOT-FOUND))
      (map-set pilots
        { pilot-id: pilot-id }
        (merge (unwrap-panic pilot) { active: false })
      )
      (ok true)
    )
  )
)

(define-read-only (get-pilot-info (pilot-id principal))
  (map-get? pilots { pilot-id: pilot-id })
)

(define-read-only (is-license-valid (pilot-id principal))
  (let ((pilot (map-get? pilots { pilot-id: pilot-id })))
    (if (is-some pilot)
      (let ((pilot-data (unwrap-panic pilot)))
        (and (get active pilot-data) (< burn-block-height (get expires-at pilot-data)))
      )
      false
    )
  )
)

(define-read-only (get-flight-record (record-id uint))
  (map-get? flight-records { record-id: record-id })
)
