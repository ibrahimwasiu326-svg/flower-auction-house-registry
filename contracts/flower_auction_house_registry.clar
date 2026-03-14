;; title: flower_auction_house_registry
;; version: 1.0.0
;; summary: Smart contract for Flower Auction House Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-AUCTION-ENDED u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-map auction-houses
  { id: uint }
  { name: (string-ascii 100), owner: principal, created-at: uint, active: bool }
)

(define-map auctions
  { id: uint }
  { house-id: uint, flower-type: (string-ascii 50), starting-price: uint, current-bid: uint, highest-bidder: (optional principal), ends-at: uint, active: bool }
)

(define-map auction-bids
  { auction-id: uint, bidder: principal }
  { bid-amount: uint, bid-time: uint }
)

(define-data-var next-house-id uint u1)
(define-data-var next-auction-id uint u1)
(define-data-var total-auctions uint u0)

(define-public (register-auction-house (name (string-ascii 100)))
  (let ((house-id (var-get next-house-id)))
    (map-set auction-houses
      { id: house-id }
      { name: name, owner: tx-sender, created-at: burn-block-height, active: true }
    )
    (var-set next-house-id (+ house-id u1))
    (ok house-id)
  )
)

(define-public (create-auction (house-id uint) (flower-type (string-ascii 50)) (starting-price uint) (duration uint))
  (let ((auction-id (var-get next-auction-id)) (house (map-get? auction-houses { id: house-id })))
    (if (is-none house)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic house)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set auctions
            { id: auction-id }
            { house-id: house-id, flower-type: flower-type, starting-price: starting-price, current-bid: starting-price, highest-bidder: none, ends-at: (+ burn-block-height duration), active: true }
          )
          (var-set next-auction-id (+ auction-id u1))
          (var-set total-auctions (+ (var-get total-auctions) u1))
          (ok auction-id)
        )
      )
    )
  )
)

(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let ((auction (map-get? auctions { id: auction-id })))
    (if (is-none auction)
      (err ERR-NOT-FOUND)
      (let ((auction-data (unwrap-panic auction)))
        (if (not (get active auction-data))
          (err ERR-AUCTION-ENDED)
          (if (>= burn-block-height (get ends-at auction-data))
            (err ERR-AUCTION-ENDED)
            (if (<= bid-amount (get current-bid auction-data))
              (err ERR-INVALID-INPUT)
              (begin
                (map-set auctions
                  { id: auction-id }
                  (merge auction-data { current-bid: bid-amount, highest-bidder: (some tx-sender) })
                )
                (map-set auction-bids
                  { auction-id: auction-id, bidder: tx-sender }
                  { bid-amount: bid-amount, bid-time: burn-block-height }
                )
                (ok bid-amount)
              )
            )
          )
        )
      )
    )
  )
)

(define-public (end-auction (auction-id uint))
  (let ((auction (map-get? auctions { id: auction-id })))
    (if (is-none auction)
      (err ERR-NOT-FOUND)
      (let ((auction-data (unwrap-panic auction)) (house (map-get? auction-houses { id: (get house-id auction-data) })))
        (if (not (is-eq (get owner (unwrap-panic house)) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set auctions
              { id: auction-id }
              (merge auction-data { active: false })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-auction-house (house-id uint))
  (map-get? auction-houses { id: house-id })
)

(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { id: auction-id })
)

(define-read-only (get-auction-stats)
  (ok { total: (var-get total-auctions), next-id: (var-get next-auction-id) })
)
