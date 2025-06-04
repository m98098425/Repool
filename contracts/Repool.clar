(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_FUNDS (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_POOL_NOT_FOUND (err u103))
(define-constant ERR_CLAIM_NOT_FOUND (err u104))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u105))
(define-constant ERR_VOTING_PERIOD_ENDED (err u106))
(define-constant ERR_ALREADY_VOTED (err u107))
(define-constant ERR_INSUFFICIENT_STAKE (err u108))

(define-data-var pool-counter uint u0)
(define-data-var claim-counter uint u0)
(define-data-var min-stake uint u1000000)

(define-map pools
  { pool-id: uint }
  {
    creator: principal,
    name: (string-ascii 50),
    total-funds: uint,
    premium-rate: uint,
    max-coverage: uint,
    active: bool,
    created-at: uint
  }
)

(define-map pool-participants
  { pool-id: uint, participant: principal }
  {
    stake: uint,
    coverage: uint,
    joined-at: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    pool-id: uint,
    claimant: principal,
    amount: uint,
    description: (string-ascii 200),
    status: (string-ascii 20),
    votes-for: uint,
    votes-against: uint,
    created-at: uint,
    voting-deadline: uint
  }
)

(define-map claim-votes
  { claim-id: uint, voter: principal }
  { vote: bool, voted-at: uint }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-public (create-pool (name (string-ascii 50)) (premium-rate uint) (max-coverage uint))
  (let
    (
      (pool-id (+ (var-get pool-counter) u1))
    )
    (asserts! (> premium-rate u0) ERR_INVALID_AMOUNT)
    (asserts! (> max-coverage u0) ERR_INVALID_AMOUNT)
    (map-set pools
      { pool-id: pool-id }
      {
        creator: tx-sender,
        name: name,
        total-funds: u0,
        premium-rate: premium-rate,
        max-coverage: max-coverage,
        active: true,
        created-at: stacks-block-height
      }
    )
    (var-set pool-counter pool-id)
    (ok pool-id)
  )
)

(define-public (join-pool (pool-id uint) (stake-amount uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (user-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
      (coverage-amount (/ (* stake-amount (get max-coverage pool)) (get premium-rate pool)))
    )
    (asserts! (get active pool) ERR_POOL_NOT_FOUND)
    (asserts! (>= stake-amount (var-get min-stake)) ERR_INSUFFICIENT_STAKE)
    (asserts! (>= user-balance stake-amount) ERR_INSUFFICIENT_FUNDS)
    (map-set user-balances
      { user: tx-sender }
      { balance: (- user-balance stake-amount) }
    )
    (map-set pools
      { pool-id: pool-id }
      (merge pool { total-funds: (+ (get total-funds pool) stake-amount) })
    )
    (map-set pool-participants
      { pool-id: pool-id, participant: tx-sender }
      {
        stake: stake-amount,
        coverage: coverage-amount,
        joined-at: stacks-block-height
      }
    )
    (ok coverage-amount)
  )
)

(define-public (deposit (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
    )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok (+ current-balance amount))
  )
)

(define-public (withdraw (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
    )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= current-balance amount) ERR_INSUFFICIENT_FUNDS)
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (map-set user-balances
      { user: tx-sender }
      { balance: (- current-balance amount) }
    )
    (ok (- current-balance amount))
  )
)

(define-public (submit-claim (pool-id uint) (amount uint) (description (string-ascii 200)))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (participant (unwrap! (map-get? pool-participants { pool-id: pool-id, participant: tx-sender }) ERR_UNAUTHORIZED))
      (claim-id (+ (var-get claim-counter) u1))
    )
    (asserts! (get active pool) ERR_POOL_NOT_FOUND)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (<= amount (get coverage participant)) ERR_INVALID_AMOUNT)
    (map-set claims
      { claim-id: claim-id }
      {
        pool-id: pool-id,
        claimant: tx-sender,
        amount: amount,
        description: description,
        status: "pending",
        votes-for: u0,
        votes-against: u0,
        created-at: stacks-block-height,
        voting-deadline: (+ stacks-block-height u144)
      }
    )
    (var-set claim-counter claim-id)
    (ok claim-id)
  )
)

(define-public (vote-on-claim (claim-id uint) (vote bool))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
      (existing-vote (map-get? claim-votes { claim-id: claim-id, voter: tx-sender }))
    )
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (<= stacks-block-height (get voting-deadline claim)) ERR_VOTING_PERIOD_ENDED)
    (asserts! (is-eq (get status claim) "pending") ERR_CLAIM_ALREADY_PROCESSED)
    (map-set claim-votes
      { claim-id: claim-id, voter: tx-sender }
      { vote: vote, voted-at: stacks-block-height }
    )
    (if vote
      (map-set claims
        { claim-id: claim-id }
        (merge claim { votes-for: (+ (get votes-for claim) u1) })
      )
      (map-set claims
        { claim-id: claim-id }
        (merge claim { votes-against: (+ (get votes-against claim) u1) })
      )
    )
    (ok true)
  )
)

(define-public (process-claim (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
      (pool (unwrap! (map-get? pools { pool-id: (get pool-id claim) }) ERR_POOL_NOT_FOUND))
      (total-votes (+ (get votes-for claim) (get votes-against claim)))
      (approved (> (get votes-for claim) (get votes-against claim)))
    )
    (asserts! (> stacks-block-height (get voting-deadline claim)) ERR_VOTING_PERIOD_ENDED)
    (asserts! (is-eq (get status claim) "pending") ERR_CLAIM_ALREADY_PROCESSED)
    (asserts! (> total-votes u0) ERR_INVALID_AMOUNT)
    (if approved
      (begin
        (asserts! (>= (get total-funds pool) (get amount claim)) ERR_INSUFFICIENT_FUNDS)
        (try! (as-contract (stx-transfer? (get amount claim) tx-sender (get claimant claim))))
        (map-set pools
          { pool-id: (get pool-id claim) }
          (merge pool { total-funds: (- (get total-funds pool) (get amount claim)) })
        )
        (map-set claims
          { claim-id: claim-id }
          (merge claim { status: "approved" })
        )
        (ok "approved")
      )
      (begin
        (map-set claims
          { claim-id: claim-id }
          (merge claim { status: "rejected" })
        )
        (ok "rejected")
      )
    )
  )
)

(define-read-only (get-pool (pool-id uint))
  (map-get? pools { pool-id: pool-id })
)

(define-read-only (get-participant (pool-id uint) (participant principal))
  (map-get? pool-participants { pool-id: pool-id, participant: participant })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-pool-count)
  (var-get pool-counter)
)

(define-read-only (get-claim-count)
  (var-get claim-counter)
)

(define-read-only (get-min-stake)
  (var-get min-stake)
)

(define-public (set-min-stake (new-min-stake uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set min-stake new-min-stake)
    (ok new-min-stake)
  )
)