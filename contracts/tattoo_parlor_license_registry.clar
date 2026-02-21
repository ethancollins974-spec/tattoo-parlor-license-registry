;; title: tattoo_parlor_license_registry
;; version: 1.0.0
;; summary: Smart contract for Tattoo Parlor License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u410)

(define-constant CONTRACT-OWNER tx-sender)
(define-constant LICENSE-VALIDITY u52560)

(define-map parlor-licenses
  { parlor-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    address: (string-ascii 150),
    license-number: (string-ascii 50),
    issued-at: uint,
    expires-at: uint,
    is-active: bool,
    sanitation-score: uint
  }
)

(define-map parlor-counter
  { key: bool }
  { count: uint }
)

(define-data-var next-parlor-id uint u1)

(define-read-only (get-license (parlor-id uint))
  (map-get? parlor-licenses { parlor-id: parlor-id })
)

(define-read-only (is-license-valid (parlor-id uint))
  (match (map-get? parlor-licenses { parlor-id: parlor-id })
    license-data
      (and
        (get is-active license-data)
        (<= burn-block-height (get expires-at license-data))
      )
    false
  )
)

(define-read-only (get-sanitation-score (parlor-id uint))
  (match (map-get? parlor-licenses { parlor-id: parlor-id })
    license-data (ok (get sanitation-score license-data))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-parlor
  (name (string-ascii 100))
  (address (string-ascii 150))
  (license-number (string-ascii 50))
)
  (let
    (
      (parlor-id (var-get next-parlor-id))
      (issued-block burn-block-height)
    )
    (map-set parlor-licenses
      { parlor-id: parlor-id }
      {
        owner: tx-sender,
        name: name,
        address: address,
        license-number: license-number,
        issued-at: issued-block,
        expires-at: (+ issued-block LICENSE-VALIDITY),
        is-active: true,
        sanitation-score: u100
      }
    )
    (var-set next-parlor-id (+ parlor-id u1))
    (ok parlor-id)
  )
)

(define-public (update-sanitation-score (parlor-id uint) (new-score uint))
  (match (map-get? parlor-licenses { parlor-id: parlor-id })
    license-data
      (if (is-eq tx-sender (get owner license-data))
        (begin
          (map-set parlor-licenses
            { parlor-id: parlor-id }
            (merge license-data { sanitation-score: new-score })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (revoke-license (parlor-id uint))
  (match (map-get? parlor-licenses { parlor-id: parlor-id })
    license-data
      (if (is-eq tx-sender (get owner license-data))
        (begin
          (map-set parlor-licenses
            { parlor-id: parlor-id }
            (merge license-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (renew-license (parlor-id uint))
  (match (map-get? parlor-licenses { parlor-id: parlor-id })
    license-data
      (if (is-eq tx-sender (get owner license-data))
        (begin
          (map-set parlor-licenses
            { parlor-id: parlor-id }
            (merge license-data
              {
                issued-at: burn-block-height,
                expires-at: (+ burn-block-height LICENSE-VALIDITY),
                is-active: true
              }
            )
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)
