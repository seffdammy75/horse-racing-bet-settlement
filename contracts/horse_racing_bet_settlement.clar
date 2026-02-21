;; title: horse_racing_bet_settlement
;; version: 1.0.0
;; summary: Smart contract for Horse Racing Bet Settlement

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-BET u400)
(define-constant ERR-RACE-SETTLED u409)
(define-constant ERR-INSUFFICIENT-FUNDS u402)

(define-data-var total-bets uint u0)
(define-data-var settlement-count uint u0)

(define-map races
  { race-id: uint }
  {
    race-name: (string-ascii 64),
    scheduled-block: uint,
    winning-horse: (optional uint),
    is-settled: bool,
    total-pool: uint
  }
)

(define-map bets
  { bet-id: uint }
  {
    race-id: uint,
    bettor: principal,
    horse-id: uint,
    amount: uint,
    placed-at: uint,
    is-claimed: bool
  }
)

(define-map user-balance
  { user: principal }
  { balance: uint }
)

(define-read-only (get-race (race-id uint))
  (map-get? races { race-id: race-id })
)

(define-read-only (get-bet (bet-id uint))
  (map-get? bets { bet-id: bet-id })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0
    (get balance (map-get? user-balance { user: user }))
  )
)

(define-public (create-race (race-id uint) (race-name (string-ascii 64)) (scheduled-block uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? races { race-id: race-id })) (err ERR-INVALID-BET))
    (map-set races
      { race-id: race-id }
      {
        race-name: race-name,
        scheduled-block: scheduled-block,
        winning-horse: none,
        is-settled: false,
        total-pool: u0
      }
    )
    (ok race-id)
  )
)

(define-public (place-bet (bet-id uint) (race-id uint) (horse-id uint) (amount uint))
  (let ((race (map-get? races { race-id: race-id })))
    (begin
      (asserts! (is-some race) (err ERR-NOT-FOUND))
      (asserts! (not (get is-settled (unwrap-panic race))) (err ERR-RACE-SETTLED))
      (asserts! (> amount u0) (err ERR-INVALID-BET))
      (map-set bets
        { bet-id: bet-id }
        {
          race-id: race-id,
          bettor: tx-sender,
          horse-id: horse-id,
          amount: amount,
          placed-at: burn-block-height,
          is-claimed: false
        }
      )
      (var-set total-bets (+ (var-get total-bets) u1))
      (ok bet-id)
    )
  )
)

(define-public (settle-race (race-id uint) (winning-horse uint))
  (let ((race (map-get? races { race-id: race-id })))
    (begin
      (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
      (asserts! (is-some race) (err ERR-NOT-FOUND))
      (asserts! (not (get is-settled (unwrap-panic race))) (err ERR-RACE-SETTLED))
      (map-set races
        { race-id: race-id }
        (merge (unwrap-panic race) {
          winning-horse: (some winning-horse),
          is-settled: true
        })
      )
      (var-set settlement-count (+ (var-get settlement-count) u1))
      (ok true)
    )
  )
)

(define-public (claim-winnings (bet-id uint))
  (let (
    (bet (map-get? bets { bet-id: bet-id }))
    (race (map-get? races { race-id: (get race-id (unwrap-panic bet)) }))
  )
    (begin
      (asserts! (is-some bet) (err ERR-NOT-FOUND))
      (asserts! (is-some race) (err ERR-NOT-FOUND))
      (asserts! (is-eq (get bettor (unwrap-panic bet)) tx-sender) (err ERR-UNAUTHORIZED))
      (asserts! (get is-settled (unwrap-panic race)) (err ERR-INVALID-BET))
      (asserts! (not (get is-claimed (unwrap-panic bet))) (err ERR-RACE-SETTLED))
      (asserts! (is-eq (get winning-horse (unwrap-panic race)) (some (get horse-id (unwrap-panic bet)))) (err ERR-INVALID-BET))
      (map-set bets
        { bet-id: bet-id }
        (merge (unwrap-panic bet) { is-claimed: true })
      )
      (ok true)
    )
  )
)

(define-public (deposit (amount uint))
  (begin
    (asserts! (> amount u0) (err ERR-INVALID-BET))
    (let ((current-balance (get-user-balance tx-sender)))
      (map-set user-balance
        { user: tx-sender }
        { balance: (+ current-balance amount) }
      )
    )
    (ok true)
  )
)
