;; title: egg_donation_registry
;; version: 1.0.0
;; summary: Smart contract for Egg Donation Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-STATUS u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-donor-id uint u0)
(define-data-var registry-active bool true)

(define-map donors
  { donor-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    age: uint,
    blood-type: (string-ascii 5),
    health-status: (string-ascii 20),
    registered-at: uint,
    donation-count: uint
  }
)

(define-map donor-by-address
  { address: principal }
  { donor-id: uint }
)

(define-map donations
  { donation-id: uint }
  {
    donor-id: uint,
    recipient-id: (optional uint),
    donation-date: uint,
    egg-count: uint,
    status: (string-ascii 15)
  }
)

(define-data-var next-donation-id uint u0)

(define-private (register-donor (name (string-ascii 100)) (age uint) (blood-type (string-ascii 5)) (health-status (string-ascii 20)))
  (let ((donor-id (var-get next-donor-id)))
    (if (is-some (map-get? donor-by-address { address: tx-sender }))
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set donors
          { donor-id: donor-id }
          {
            address: tx-sender,
            name: name,
            age: age,
            blood-type: blood-type,
            health-status: health-status,
            registered-at: burn-block-height,
            donation-count: u0
          }
        )
        (map-set donor-by-address
          { address: tx-sender }
          { donor-id: donor-id }
        )
        (var-set next-donor-id (+ donor-id u1))
        (ok donor-id)
      )
    )
  )
)

(define-private (record-donation (donor-id uint) (egg-count uint))
  (let ((donation-id (var-get next-donation-id)))
    (match (map-get? donors { donor-id: donor-id })
      donor-record
      (begin
        (map-set donations
          { donation-id: donation-id }
          {
            donor-id: donor-id,
            recipient-id: none,
            donation-date: burn-block-height,
            egg-count: egg-count,
            status: "pending"
          }
        )
        (map-set donors
          { donor-id: donor-id }
          (merge donor-record { donation-count: (+ (get donation-count donor-record) u1) })
        )
        (var-set next-donation-id (+ donation-id u1))
        (ok donation-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-private (assign-recipient (donation-id uint) (recipient-id uint))
  (match (map-get? donations { donation-id: donation-id })
    donation-record
    (begin
      (map-set donations
        { donation-id: donation-id }
        (merge donation-record { recipient-id: (some recipient-id), status: "assigned" })
      )
      (ok true)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-private (update-donation-status (donation-id uint) (new-status (string-ascii 15)))
  (match (map-get? donations { donation-id: donation-id })
    donation-record
    (begin
      (map-set donations
        { donation-id: donation-id }
        (merge donation-record { status: new-status })
      )
      (ok true)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-donor (donor-id uint))
  (map-get? donors { donor-id: donor-id })
)

(define-read-only (get-donation (donation-id uint))
  (map-get? donations { donation-id: donation-id })
)

(define-read-only (get-donor-by-address (address principal))
  (match (map-get? donor-by-address { address: address })
    record (ok (get donor-id record))
    (err ERR-NOT-FOUND)
  )
)
