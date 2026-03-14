;; title: charitable_foundation_registry
;; version: 1.0.0
;; summary: Smart contract for Charitable Foundation Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-foundations uint u0)
(define-data-var registry-active bool true)

(define-map foundations
  { foundation-id: uint }
  {
    name: (string-ascii 100),
    mission: (string-ascii 500),
    founder: principal,
    created-at: uint,
    donation-address: principal,
    verified: bool,
    total-donations: uint
  }
)

(define-map foundation-by-address
  { address: principal }
  { foundation-id: uint }
)

(define-map donations
  { donation-id: uint }
  {
    foundation-id: uint,
    donor: principal,
    amount: uint,
    timestamp: uint
  }
)

(define-data-var donation-counter uint u0)

(define-public (register-foundation (name (string-ascii 100)) (mission (string-ascii 500)) (donation-address principal))
  (let ((foundation-id (+ (var-get total-foundations) u1)))
    (asserts! (var-get registry-active) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? foundation-by-address { address: tx-sender })) (err ERR-ALREADY-EXISTS))
    (map-set foundations
      { foundation-id: foundation-id }
      {
        name: name,
        mission: mission,
        founder: tx-sender,
        created-at: burn-block-height,
        donation-address: donation-address,
        verified: false,
        total-donations: u0
      }
    )
    (map-set foundation-by-address { address: tx-sender } { foundation-id: foundation-id })
    (var-set total-foundations foundation-id)
    (ok foundation-id)
  )
)

(define-public (verify-foundation (foundation-id uint))
  (let ((foundation (map-get? foundations { foundation-id: foundation-id })))
    (asserts! (is-some foundation) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (match foundation
      fund (begin
        (map-set foundations
          { foundation-id: foundation-id }
          (merge fund { verified: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (donate (foundation-id uint) (amount uint))
  (let (
    (foundation (map-get? foundations { foundation-id: foundation-id }))
    (donation-id (+ (var-get donation-counter) u1))
  )
    (asserts! (is-some foundation) (err ERR-NOT-FOUND))
    (asserts! (> amount u0) (err ERR-INVALID-INPUT))
    (match foundation
      fund (begin
        (map-set donations
          { donation-id: donation-id }
          {
            foundation-id: foundation-id,
            donor: tx-sender,
            amount: amount,
            timestamp: burn-block-height
          }
        )
        (map-set foundations
          { foundation-id: foundation-id }
          (merge fund { total-donations: (+ (get total-donations fund) amount) })
        )
        (var-set donation-counter donation-id)
        (ok donation-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-registry)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (var-set registry-active false)
    (ok true)
  )
)

(define-read-only (get-foundation (foundation-id uint))
  (map-get? foundations { foundation-id: foundation-id })
)

(define-read-only (get-foundation-by-founder (founder principal))
  (map-get? foundation-by-address { address: founder })
)

(define-read-only (get-total-foundations)
  (ok (var-get total-foundations))
)
