;; title: fishing_license_permit_system
;; version: 1.0.0
;; summary: Smart contract for Fishing License Permit System

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-constant ADMIN tx-sender)
(define-constant LICENSE-DURATION u31536000)

(define-map licenses { license-id: uint } {
  holder: principal,
  license-type: (string-ascii 20),
  issue-date: uint,
  expiration-date: uint,
  active: bool,
  waters: (string-ascii 100)
})

(define-map license-fees { license-type: (string-ascii 20) } {
  fee-amount: uint,
  max-licenses: uint
})

(define-map holder-licenses { holder: principal } {
  license-count: uint,
  last-issued: uint
})

(define-data-var license-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-public (register-license-type (license-type (string-ascii 20)) (fee-amount uint) (max-licenses uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (> fee-amount u0) (err ERR-INVALID-AMOUNT))
    (map-set license-fees
      { license-type: license-type }
      { fee-amount: fee-amount, max-licenses: max-licenses }
    )
    (ok true)
  )
)

(define-public (issue-license (holder principal) (license-type (string-ascii 20)) (waters (string-ascii 100)))
  (let (
    (license-id (var-get license-counter))
    (license-info (map-get? license-fees { license-type: license-type }))
    (current-count (default-to { license-count: u0, last-issued: u0 } (map-get? holder-licenses { holder: holder })))
  )
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some license-info) (err ERR-NOT-FOUND))
    (map-set licenses
      { license-id: license-id }
      {
        holder: holder,
        license-type: license-type,
        issue-date: burn-block-height,
        expiration-date: (+ burn-block-height LICENSE-DURATION),
        active: true,
        waters: waters
      }
    )
    (map-set holder-licenses
      { holder: holder }
      {
        license-count: (+ (get license-count current-count) u1),
        last-issued: burn-block-height
      }
    )
    (var-set license-counter (+ (var-get license-counter) u1))
    (ok license-id)
  )
)

(define-public (renew-license (license-id uint))
  (let (
    (license (map-get? licenses { license-id: license-id }))
  )
    (asserts! (is-some license) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (get holder (unwrap-panic license))) (err ERR-UNAUTHORIZED))
    (map-set licenses
      { license-id: license-id }
      (merge (unwrap-panic license) {
        issue-date: burn-block-height,
        expiration-date: (+ burn-block-height LICENSE-DURATION),
        active: true
      })
    )
    (ok true)
  )
)

(define-public (revoke-license (license-id uint))
  (let (
    (license (map-get? licenses { license-id: license-id }))
  )
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some license) (err ERR-NOT-FOUND))
    (map-set licenses
      { license-id: license-id }
      (merge (unwrap-panic license) { active: false })
    )
    (ok true)
  )
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (is-license-active (license-id uint))
  (let (
    (license (map-get? licenses { license-id: license-id }))
  )
    (if (is-none license)
      (ok false)
      (ok (and (get active (unwrap-panic license)) (> (get expiration-date (unwrap-panic license)) burn-block-height)))
    )
  )
)

(define-read-only (get-license-type-fee (license-type (string-ascii 20)))
  (map-get? license-fees { license-type: license-type })
)
