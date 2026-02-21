;; title: freight_broker_load_board
;; version: 1.0.0
;; summary: Smart contract for Freight Broker Load Board

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-LOAD-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-load-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map loads
  { load-id: uint }
  {
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    weight: uint,
    rate: uint,
    status: (string-ascii 20),
    carrier: (optional principal),
    shipper: principal,
    created-at: uint,
    pickup-date: uint
  }
)

(define-map load-bids
  { load-id: uint, bidder: principal }
  {
    bid-rate: uint,
    bid-time: uint
  }
)

(define-map carrier-ratings
  { carrier: principal }
  {
    total-loads: uint,
    avg-rating: uint
  }
)

(define-read-only (get-load (load-id uint))
  (map-get? loads { load-id: load-id })
)

(define-read-only (get-load-bids (load-id uint) (bidder principal))
  (map-get? load-bids { load-id: load-id, bidder: bidder })
)

(define-read-only (get-carrier-rating (carrier principal))
  (map-get? carrier-ratings { carrier: carrier })
)

(define-public (post-load (origin (string-ascii 100)) (destination (string-ascii 100)) (weight uint) (rate uint) (pickup-date uint))
  (let ((load-id (var-get next-load-id)))
    (if (and (> weight u0) (> rate u0))
      (begin
        (map-set loads
          { load-id: load-id }
          {
            origin: origin,
            destination: destination,
            weight: weight,
            rate: rate,
            status: "open",
            carrier: none,
            shipper: tx-sender,
            created-at: burn-block-height,
            pickup-date: pickup-date
          }
        )
        (var-set next-load-id (+ load-id u1))
        (ok load-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (submit-bid (load-id uint) (bid-rate uint))
  (let ((load (map-get? loads { load-id: load-id })))
    (if (is-some load)
      (begin
        (map-set load-bids
          { load-id: load-id, bidder: tx-sender }
          {
            bid-rate: bid-rate,
            bid-time: burn-block-height
          }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (accept-bid (load-id uint) (carrier principal))
  (let ((load (map-get? loads { load-id: load-id })))
    (if (is-some load)
      (let ((load-data (unwrap! load (err ERR-NOT-FOUND))))
        (if (is-eq tx-sender (get shipper load-data))
          (begin
            (map-set loads
              { load-id: load-id }
              (merge load-data { carrier: (some carrier), status: "assigned" })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-load (load-id uint) (rating uint))
  (let ((load (map-get? loads { load-id: load-id })))
    (if (is-some load)
      (let ((load-data (unwrap! load (err ERR-NOT-FOUND)))
            (carrier-addr (get carrier load-data)))
        (if (is-some carrier-addr)
          (begin
            (map-set loads
              { load-id: load-id }
              (merge load-data { status: "completed" })
            )
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-load (load-id uint))
  (let ((load (map-get? loads { load-id: load-id })))
    (if (is-some load)
      (let ((load-data (unwrap! load (err ERR-NOT-FOUND))))
        (if (is-eq tx-sender (get shipper load-data))
          (begin
            (map-set loads
              { load-id: load-id }
              (merge load-data { status: "cancelled" })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)
