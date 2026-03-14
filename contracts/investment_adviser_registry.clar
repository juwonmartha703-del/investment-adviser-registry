;; title: investment_adviser_registry
;; version: 1.0.0
;; summary: Smart contract for Investment Adviser Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-map advisers
  { adviser-id: uint }
  {
    name: (string-ascii 100),
    firm-name: (string-ascii 100),
    registration-number: (string-ascii 50),
    principal: principal,
    aum: uint,
    registration-date: uint,
    is-active: bool
  }
)

(define-map adviser-licenses
  { adviser-id: uint, license-type: (string-ascii 30) }
  {
    license-code: (string-ascii 50),
    issued-date: uint,
    expiration-date: uint,
    is-valid: bool
  }
)

(define-data-var total-advisers uint u0)
(define-data-var next-adviser-id uint u1)

(define-public (register-adviser (name (string-ascii 100)) (firm-name (string-ascii 100)) (reg-number (string-ascii 50)) (initial-aum uint))
  (let
    ((adviser-id (var-get next-adviser-id)))
    (if (is-some (map-get? advisers { adviser-id: adviser-id }))
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set advisers
          { adviser-id: adviser-id }
          {
            name: name,
            firm-name: firm-name,
            registration-number: reg-number,
            principal: tx-sender,
            aum: initial-aum,
            registration-date: burn-block-height,
            is-active: true
          }
        )
        (var-set next-adviser-id (+ adviser-id u1))
        (var-set total-advisers (+ (var-get total-advisers) u1))
        (ok adviser-id)
      )
    )
  )
)

(define-public (add-license (adviser-id uint) (license-type (string-ascii 30)) (license-code (string-ascii 50)) (expiration-blocks uint))
  (let
    ((adviser (map-get? advisers { adviser-id: adviser-id })))
    (if (is-none adviser)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get principal (unwrap! adviser (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set adviser-licenses
            { adviser-id: adviser-id, license-type: license-type }
            {
              license-code: license-code,
              issued-date: burn-block-height,
              expiration-date: (+ burn-block-height expiration-blocks),
              is-valid: true
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (update-aum (adviser-id uint) (new-aum uint))
  (let
    ((adviser (map-get? advisers { adviser-id: adviser-id })))
    (if (is-none adviser)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get principal (unwrap! adviser (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set advisers
            { adviser-id: adviser-id }
            (merge (unwrap! adviser (err ERR-NOT-FOUND)) { aum: new-aum })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-adviser (adviser-id uint))
  (let
    ((adviser (map-get? advisers { adviser-id: adviser-id })))
    (if (is-none adviser)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get principal (unwrap! adviser (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set advisers
            { adviser-id: adviser-id }
            (merge (unwrap! adviser (err ERR-NOT-FOUND)) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-adviser-details (adviser-id uint))
  (map-get? advisers { adviser-id: adviser-id })
)

(define-read-only (get-licence-info (adviser-id uint) (license-type (string-ascii 30)))
  (map-get? adviser-licenses { adviser-id: adviser-id, license-type: license-type })
)

(define-read-only (get-total-advisers)
  (var-get total-advisers)
)
