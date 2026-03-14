;; title: business_license_renewal_registry
;; version: 1.0.0
;; summary: Smart contract for Business License Renewal Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-EXPIRED u403)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-constant LICENSE-DURATION u31536000)

(define-map licenses
  { license-id: uint }
  {
    owner: principal,
    business-name: (string-ascii 100),
    license-type: (string-ascii 50),
    issued-at: uint,
    renewal-date: uint,
    is-active: bool
  }
)

(define-map renewals
  { license-id: uint }
  {
    renewal-at: uint,
    renewed-by: principal,
    expiry-date: uint,
    status: (string-ascii 20)
  }
)

(define-data-var next-license-id uint u1)
(define-data-var total-licenses uint u0)

(define-public (register-license (business-name (string-ascii 100)) (license-type (string-ascii 50)))
  (let
    (
      (license-id (var-get next-license-id))
      (current-height burn-block-height)
    )
    (if (> (len business-name) u0)
      (begin
        (map-set licenses
          { license-id: license-id }
          {
            owner: tx-sender,
            business-name: business-name,
            license-type: license-type,
            issued-at: current-height,
            renewal-date: (+ current-height LICENSE-DURATION),
            is-active: true
          }
        )
        (var-set next-license-id (+ license-id u1))
        (var-set total-licenses (+ (var-get total-licenses) u1))
        (ok license-id)
      )
      (err ERR-INVALID-LICENSE)
    )
  )
)

(define-public (renew-license (license-id uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
      (current-height burn-block-height)
    )
    (match license
      license-data
      (if (is-eq (get owner license-data) tx-sender)
        (let
          (
            (new-expiry (+ current-height LICENSE-DURATION))
          )
          (begin
            (map-set licenses
              { license-id: license-id }
              (merge license-data { renewal-date: new-expiry, is-active: true })
            )
            (map-set renewals
              { license-id: license-id }
              {
                renewal-at: current-height,
                renewed-by: tx-sender,
                expiry-date: new-expiry,
                status: "renewed"
              }
            )
            (ok true)
          )
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-license (license-id uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
    )
    (match license
      license-data
      (if (is-eq (get owner license-data) tx-sender)
        (begin
          (map-set licenses
            { license-id: license-id }
            (merge license-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-renewal-status (license-id uint))
  (map-get? renewals { license-id: license-id })
)

(define-read-only (is-license-active (license-id uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
      (current-height burn-block-height)
    )
    (match license
      license-data
      (and
        (get is-active license-data)
        (> (get renewal-date license-data) current-height)
      )
      false
    )
  )
)

(define-read-only (get-total-licenses)
  (ok (var-get total-licenses))
)
