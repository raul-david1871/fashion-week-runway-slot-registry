;; title: fashion_week_runway_slot_registry
;; version: 1.0.0
;; summary: Smart contract for Fashion Week Runway Slot Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-SLOT-BOOKED u409)
(define-constant ERR-INVALID-TIME u400)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-slot-id uint u0)
(define-data-var registration-fee uint u1000000)

(define-map runway-slots
  { slot-id: uint }
  {
    designer-name: (string-ascii 100),
    designer-principal: principal,
    time-slot: uint,
    collection-theme: (string-ascii 200),
    is-booked: bool,
    created-at: uint
  }
)

(define-map designer-bookings
  { designer: principal }
  { booked-slots: (list 50 uint) }
)

(define-map slot-payments
  { slot-id: uint }
  { amount-paid: uint, paid-at: uint }
)

(define-public (register-runway-slot (designer-name (string-ascii 100)) (time-slot uint) (collection-theme (string-ascii 200)))
  (let ((slot-id (var-get next-slot-id)))
    (if (< time-slot burn-block-height)
      (err ERR-INVALID-TIME)
      (begin
        (map-set runway-slots
          { slot-id: slot-id }
          {
            designer-name: designer-name,
            designer-principal: tx-sender,
            time-slot: time-slot,
            collection-theme: collection-theme,
            is-booked: false,
            created-at: burn-block-height
          }
        )
        (var-set next-slot-id (+ slot-id u1))
        (ok slot-id)
      )
    )
  )
)

(define-public (book-runway-slot (slot-id uint))
  (let ((slot (map-get? runway-slots { slot-id: slot-id })))
    (match slot
      slot-data
      (if (get is-booked slot-data)
        (err ERR-SLOT-BOOKED)
        (begin
          (try! (stx-transfer? (var-get registration-fee) tx-sender (var-get contract-owner)))
          (map-set runway-slots
            { slot-id: slot-id }
            (merge slot-data { is-booked: true, designer-principal: tx-sender })
          )
          (map-set slot-payments
            { slot-id: slot-id }
            { amount-paid: (var-get registration-fee), paid-at: burn-block-height }
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-slot-theme (slot-id uint) (new-theme (string-ascii 200)))
  (let ((slot (map-get? runway-slots { slot-id: slot-id })))
    (match slot
      slot-data
      (if (not (is-eq (get designer-principal slot-data) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set runway-slots
            { slot-id: slot-id }
            (merge slot-data { collection-theme: new-theme })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (set-registration-fee (new-fee uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (begin
      (var-set registration-fee new-fee)
      (ok true)
    )
  )
)

(define-public (cancel-slot-booking (slot-id uint))
  (let ((slot (map-get? runway-slots { slot-id: slot-id })))
    (match slot
      slot-data
      (if (not (is-eq (get designer-principal slot-data) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set runway-slots
            { slot-id: slot-id }
            (merge slot-data { is-booked: false })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-runway-slot (slot-id uint))
  (map-get? runway-slots { slot-id: slot-id })
)

(define-read-only (get-slot-payment-info (slot-id uint))
  (map-get? slot-payments { slot-id: slot-id })
)

(define-read-only (is-slot-available (slot-id uint))
  (let ((slot (map-get? runway-slots { slot-id: slot-id })))
    (match slot
      slot-data (not (get is-booked slot-data))
      false
    )
  )
)
