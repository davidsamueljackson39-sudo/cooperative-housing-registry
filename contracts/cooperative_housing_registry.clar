;; title: cooperative_housing_registry
;; version: 1.0.0
;; summary: Smart contract for Cooperative Housing Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-units uint u0)
(define-data-var total-members uint u0)

(define-map housing-units
  { unit-id: uint }
  {
    address: (string-ascii 100),
    owner: principal,
    sq-feet: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map member-records
  { member-id: uint }
  {
    name: (string-ascii 100),
    principal: principal,
    unit-id: uint,
    shares: uint,
    joined-at: uint,
    active: bool
  }
)

(define-map unit-ownership
  { unit-id: uint }
  { owner: principal, stake: uint }
)

(define-read-only (get-unit-info (unit-id uint))
  (map-get? housing-units { unit-id: unit-id })
)

(define-read-only (get-member-info (member-id uint))
  (map-get? member-records { member-id: member-id })
)

(define-read-only (get-stats)
  {
    total-units: (var-get total-units),
    total-members: (var-get total-members)
  }
)

(define-public (register-housing-unit
  (unit-id uint)
  (address (string-ascii 100))
  (sq-feet uint)
)
  (let
    (
      (existing (map-get? housing-units { unit-id: unit-id }))
    )
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set housing-units
          { unit-id: unit-id }
          {
            address: address,
            owner: tx-sender,
            sq-feet: sq-feet,
            created-at: burn-block-height,
            status: "available"
          }
        )
        (map-set unit-ownership
          { unit-id: unit-id }
          { owner: tx-sender, stake: u100 }
        )
        (var-set total-units (+ (var-get total-units) u1))
        (ok unit-id)
      )
    )
  )
)

(define-public (register-member
  (member-id uint)
  (name (string-ascii 100))
  (unit-id uint)
  (shares uint)
)
  (let
    (
      (unit (map-get? housing-units { unit-id: unit-id }))
      (existing-member (map-get? member-records { member-id: member-id }))
    )
    (if (is-none unit)
      (err ERR-NOT-FOUND)
      (if (is-some existing-member)
        (err ERR-ALREADY-EXISTS)
        (begin
          (map-set member-records
            { member-id: member-id }
            {
              name: name,
              principal: tx-sender,
              unit-id: unit-id,
              shares: shares,
              joined-at: burn-block-height,
              active: true
            }
          )
          (var-set total-members (+ (var-get total-members) u1))
          (ok member-id)
        )
      )
    )
  )
)

(define-public (deactivate-member (member-id uint))
  (let
    (
      (member (map-get? member-records { member-id: member-id }))
    )
    (if (is-none member)
      (err ERR-NOT-FOUND)
      (let
        (
          (member-data (unwrap-panic member))
        )
        (if (not (is-eq (get principal member-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set member-records
              { member-id: member-id }
              (merge member-data { active: false })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (update-unit-status
  (unit-id uint)
  (new-status (string-ascii 20))
)
  (let
    (
      (unit (map-get? housing-units { unit-id: unit-id }))
    )
    (if (is-none unit)
      (err ERR-NOT-FOUND)
      (let
        (
          (unit-data (unwrap-panic unit))
        )
        (if (not (is-eq (get owner unit-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set housing-units
              { unit-id: unit-id }
              (merge unit-data { status: new-status })
            )
            (ok true)
          )
        )
      )
    )
  )
)
