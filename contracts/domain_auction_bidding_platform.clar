;; title: domain_auction_bidding_platform
;; version: 1.0.0
;; summary: Smart contract for Domain Auction Bidding Platform

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-BID u400)
(define-constant ERR-AUCTION-CLOSED u401)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var auction-counter uint u0)
(define-data-var minimum-bid-increment uint u1000000)

(define-map domains
  { domain-name: (string-ascii 50) }
  {
    auction-id: uint,
    seller: principal,
    reserve-price: uint,
    highest-bid: uint,
    highest-bidder: (optional principal),
    created-at: uint,
    ends-at: uint,
    is-active: bool
  }
)

(define-map bids
  { auction-id: uint, bidder: principal }
  { amount: uint, bid-time: uint }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-public (create-auction (domain-name (string-ascii 50)) (reserve-price uint) (duration uint))
  (let
    (
      (auction-id (+ (var-get auction-counter) u1))
      (ends-at (+ burn-block-height duration))
    )
    (if (is-some (map-get? domains { domain-name: domain-name }))
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set domains
          { domain-name: domain-name }
          {
            auction-id: auction-id,
            seller: tx-sender,
            reserve-price: reserve-price,
            highest-bid: u0,
            highest-bidder: none,
            created-at: burn-block-height,
            ends-at: ends-at,
            is-active: true
          }
        )
        (var-set auction-counter auction-id)
        (ok auction-id)
      )
    )
  )
)

(define-public (place-bid (domain-name (string-ascii 50)) (bid-amount uint))
  (let
    (
      (auction (map-get? domains { domain-name: domain-name }))
    )
    (match auction
      auction-data
      (if (not (get is-active auction-data))
        (err ERR-AUCTION-CLOSED)
        (if (< burn-block-height (get ends-at auction-data))
          (if (>= bid-amount (+ (get highest-bid auction-data) (var-get minimum-bid-increment)))
            (begin
              (map-set bids
                { auction-id: (get auction-id auction-data), bidder: tx-sender }
                { amount: bid-amount, bid-time: burn-block-height }
              )
              (map-set domains
                { domain-name: domain-name }
                (merge auction-data
                  {
                    highest-bid: bid-amount,
                    highest-bidder: (some tx-sender)
                  }
                )
              )
              (ok true)
            )
            (err ERR-INVALID-BID)
          )
          (err ERR-AUCTION-CLOSED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (close-auction (domain-name (string-ascii 50)))
  (let
    (
      (auction (map-get? domains { domain-name: domain-name }))
    )
    (match auction
      auction-data
      (if (and (is-eq tx-sender (get seller auction-data)) (>= burn-block-height (get ends-at auction-data)))
        (begin
          (map-set domains
            { domain-name: domain-name }
            (merge auction-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (claim-domain (domain-name (string-ascii 50)))
  (let
    (
      (auction (map-get? domains { domain-name: domain-name }))
    )
    (match auction
      auction-data
      (match (get highest-bidder auction-data)
        winner
        (if (and (is-eq tx-sender winner) (not (get is-active auction-data)))
          (ok domain-name)
          (err ERR-UNAUTHORIZED)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-auction (domain-name (string-ascii 50)))
  (map-get? domains { domain-name: domain-name })
)

(define-read-only (get-highest-bid (domain-name (string-ascii 50)))
  (let
    (
      (auction (map-get? domains { domain-name: domain-name }))
    )
    (match auction
      auction-data
      (ok (get highest-bid auction-data))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (is-auction-active (domain-name (string-ascii 50)))
  (let
    (
      (auction (map-get? domains { domain-name: domain-name }))
    )
    (match auction
      auction-data
      (ok (and (get is-active auction-data) (< burn-block-height (get ends-at auction-data))))
      (err ERR-NOT-FOUND)
    )
  )
)
