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
(define-constant ERR_REBALANCE_TOO_FREQUENT (err u109))
(define-constant ERR_INVALID_RISK_SCORE (err u110))
(define-constant ERR_POOL_TOO_YOUNG (err u111))
(define-constant ERR_INSUFFICIENT_ACTIVITY (err u112))
(define-constant ERR_DELEGATION_NOT_FOUND (err u113))
(define-constant ERR_ALREADY_DELEGATED (err u114))
(define-constant ERR_CANNOT_DELEGATE_TO_SELF (err u115))
(define-constant ERR_DELEGATE_NOT_QUALIFIED (err u116))
(define-constant ERR_DELEGATION_COOLDOWN (err u117))
(define-constant ERR_INSUFFICIENT_DELEGATION_POWER (err u118))

(define-data-var pool-counter uint u0)
(define-data-var claim-counter uint u0)
(define-data-var min-stake uint u1000000)
(define-data-var rebalance-cooldown uint u1008)
(define-data-var min-pool-age uint u144)
(define-data-var risk-adjustment-factor uint u100)
(define-data-var delegation-cooldown uint u144)
(define-data-var min-delegate-stake uint u5000000)

(define-map pools
  { pool-id: uint }
  {
    creator: principal,
    name: (string-ascii 50),
    total-funds: uint,
    premium-rate: uint,
    max-coverage: uint,
    active: bool,
    created-at: uint,
    last-rebalance: uint,
    risk-score: uint,
    total-claims: uint,
    total-payouts: uint,
    participant-count: uint,
    performance-score: uint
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

(define-map pool-metrics
  { pool-id: uint }
  {
    claim-frequency: uint,
    avg-claim-amount: uint,
    approval-rate: uint,
    utilization-rate: uint,
    liquidity-ratio: uint
  }
)

(define-map rebalance-history
  { pool-id: uint, rebalance-id: uint }
  {
    old-premium-rate: uint,
    new-premium-rate: uint,
    old-max-coverage: uint,
    new-max-coverage: uint,
    trigger-reason: (string-ascii 50),
    executed-at: uint
  }
)

(define-map delegations
  { pool-id: uint, delegator: principal }
  {
    delegate: principal,
    delegated-at: uint,
    vote-power: uint,
    active: bool
  }
)

(define-map delegate-stats
  { pool-id: uint, delegate: principal }
  {
    total-delegated-power: uint,
    delegator-count: uint,
    votes-cast: uint,
    reputation-score: uint,
    last-vote: uint
  }
)

(define-map delegate-registrations
  { pool-id: uint, delegate: principal }
  {
    registered-at: uint,
    min-stake-met: bool,
    bio: (string-ascii 100),
    active: bool
  }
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
        created-at: stacks-block-height,
        last-rebalance: u0,
        risk-score: u500,
        total-claims: u0,
        total-payouts: u0,
        participant-count: u0,
        performance-score: u1000
      }
    )
    (map-set pool-metrics
      { pool-id: pool-id }
      {
        claim-frequency: u0,
        avg-claim-amount: u0,
        approval-rate: u0,
        utilization-rate: u0,
        liquidity-ratio: u1000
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
      (merge pool { 
        total-funds: (+ (get total-funds pool) stake-amount),
        participant-count: (+ (get participant-count pool) u1)
      })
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
    (map-set pools
      { pool-id: pool-id }
      (merge pool { total-claims: (+ (get total-claims pool) u1) })
    )
    (var-set claim-counter claim-id)
    (ok claim-id)
  )
)

(define-public (register-delegate (pool-id uint) (bio (string-ascii 100)))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (participant (unwrap! (map-get? pool-participants { pool-id: pool-id, participant: tx-sender }) ERR_UNAUTHORIZED))
      (existing-registration (map-get? delegate-registrations { pool-id: pool-id, delegate: tx-sender }))
      (min-stake-required (var-get min-delegate-stake))
      (meets-stake-requirement (>= (get stake participant) min-stake-required))
    )
    (asserts! (get active pool) ERR_POOL_NOT_FOUND)
    (asserts! (is-none existing-registration) ERR_ALREADY_DELEGATED)
    (asserts! meets-stake-requirement ERR_DELEGATE_NOT_QUALIFIED)
    (map-set delegate-registrations
      { pool-id: pool-id, delegate: tx-sender }
      {
        registered-at: stacks-block-height,
        min-stake-met: meets-stake-requirement,
        bio: bio,
        active: true
      }
    )
    (map-set delegate-stats
      { pool-id: pool-id, delegate: tx-sender }
      {
        total-delegated-power: u0,
        delegator-count: u0,
        votes-cast: u0,
        reputation-score: u1000,
        last-vote: u0
      }
    )
    (ok true)
  )
)

(define-public (delegate-voting-power (pool-id uint) (delegate principal))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (delegator-participant (unwrap! (map-get? pool-participants { pool-id: pool-id, participant: tx-sender }) ERR_UNAUTHORIZED))
      (delegate-registration (unwrap! (map-get? delegate-registrations { pool-id: pool-id, delegate: delegate }) ERR_DELEGATE_NOT_QUALIFIED))
      (existing-delegation (map-get? delegations { pool-id: pool-id, delegator: tx-sender }))
      (vote-power (get stake delegator-participant))
      (current-stats (default-to 
        { total-delegated-power: u0, delegator-count: u0, votes-cast: u0, reputation-score: u1000, last-vote: u0 }
        (map-get? delegate-stats { pool-id: pool-id, delegate: delegate })))
    )
    (asserts! (get active pool) ERR_POOL_NOT_FOUND)
    (asserts! (get active delegate-registration) ERR_DELEGATE_NOT_QUALIFIED)
    (asserts! (not (is-eq tx-sender delegate)) ERR_CANNOT_DELEGATE_TO_SELF)
    (asserts! (is-none existing-delegation) ERR_ALREADY_DELEGATED)
    (map-set delegations
      { pool-id: pool-id, delegator: tx-sender }
      {
        delegate: delegate,
        delegated-at: stacks-block-height,
        vote-power: vote-power,
        active: true
      }
    )
    (map-set delegate-stats
      { pool-id: pool-id, delegate: delegate }
      {
        total-delegated-power: (+ (get total-delegated-power current-stats) vote-power),
        delegator-count: (+ (get delegator-count current-stats) u1),
        votes-cast: (get votes-cast current-stats),
        reputation-score: (get reputation-score current-stats),
        last-vote: (get last-vote current-stats)
      }
    )
    (ok true)
  )
)

(define-public (revoke-delegation (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (delegation (unwrap! (map-get? delegations { pool-id: pool-id, delegator: tx-sender }) ERR_DELEGATION_NOT_FOUND))
      (delegate (get delegate delegation))
      (vote-power (get vote-power delegation))
      (current-stats (unwrap! (map-get? delegate-stats { pool-id: pool-id, delegate: delegate }) ERR_DELEGATION_NOT_FOUND))
      (last-delegation-time (get delegated-at delegation))
      (cooldown-period (var-get delegation-cooldown))
      (cooldown-passed (> (- stacks-block-height last-delegation-time) cooldown-period))
    )
    (asserts! (get active pool) ERR_POOL_NOT_FOUND)
    (asserts! (get active delegation) ERR_DELEGATION_NOT_FOUND)
    (asserts! cooldown-passed ERR_DELEGATION_COOLDOWN)
    (map-set delegations
      { pool-id: pool-id, delegator: tx-sender }
      (merge delegation { active: false })
    )
    (map-set delegate-stats
      { pool-id: pool-id, delegate: delegate }
      {
        total-delegated-power: (- (get total-delegated-power current-stats) vote-power),
        delegator-count: (- (get delegator-count current-stats) u1),
        votes-cast: (get votes-cast current-stats),
        reputation-score: (get reputation-score current-stats),
        last-vote: (get last-vote current-stats)
      }
    )
    (ok true)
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

(define-public (delegate-vote-on-claim (claim-id uint) (vote bool))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
      (existing-vote (map-get? claim-votes { claim-id: claim-id, voter: tx-sender }))
      (delegate-registration (unwrap! (map-get? delegate-registrations { pool-id: (get pool-id claim), delegate: tx-sender }) ERR_DELEGATE_NOT_QUALIFIED))
      (current-stats (unwrap! (map-get? delegate-stats { pool-id: (get pool-id claim), delegate: tx-sender }) ERR_DELEGATE_NOT_QUALIFIED))
      (voting-power (get total-delegated-power current-stats))
    )
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (<= stacks-block-height (get voting-deadline claim)) ERR_VOTING_PERIOD_ENDED)
    (asserts! (is-eq (get status claim) "pending") ERR_CLAIM_ALREADY_PROCESSED)
    (asserts! (get active delegate-registration) ERR_DELEGATE_NOT_QUALIFIED)
    (asserts! (> voting-power u0) ERR_INSUFFICIENT_DELEGATION_POWER)
    (map-set claim-votes
      { claim-id: claim-id, voter: tx-sender }
      { vote: vote, voted-at: stacks-block-height }
    )
    (if vote
      (map-set claims
        { claim-id: claim-id }
        (merge claim { votes-for: (+ (get votes-for claim) voting-power) })
      )
      (map-set claims
        { claim-id: claim-id }
        (merge claim { votes-against: (+ (get votes-against claim) voting-power) })
      )
    )
    (map-set delegate-stats
      { pool-id: (get pool-id claim), delegate: tx-sender }
      {
        total-delegated-power: (get total-delegated-power current-stats),
        delegator-count: (get delegator-count current-stats),
        votes-cast: (+ (get votes-cast current-stats) u1),
        reputation-score: (if (< (+ (get reputation-score current-stats) u10) u2000) 
                           (+ (get reputation-score current-stats) u10) 
                           u2000),
        last-vote: stacks-block-height
      }
    )
    (ok voting-power)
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
          (merge pool { 
            total-funds: (- (get total-funds pool) (get amount claim)),
            total-payouts: (+ (get total-payouts pool) (get amount claim))
          })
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

(define-private (calculate-risk-score (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) (err u0)))
      (metrics (unwrap! (map-get? pool-metrics { pool-id: pool-id }) (err u0)))
      (claim-rate (if (> (get participant-count pool) u0) 
                    (/ (* (get total-claims pool) u1000) (get participant-count pool)) 
                    u0))
      (payout-rate (if (> (get total-funds pool) u0) 
                     (/ (* (get total-payouts pool) u1000) (get total-funds pool)) 
                     u0))
      (frequency-score (if (> claim-rate u100) u800 u200))
      (payout-score (if (> payout-rate u500) u800 u200))
      (liquidity-score (if (< (get liquidity-ratio metrics) u300) u800 u200))
      (combined-score (+ frequency-score (+ payout-score liquidity-score)))
    )
    (ok (if (< combined-score u1000) combined-score u1000))
  )
)

(define-private (calculate-optimal-premium (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) (err u0)))
      (risk-score (unwrap! (calculate-risk-score pool-id) (err u0)))
      (base-premium (get premium-rate pool))
      (risk-multiplier (if (> risk-score u700) u150 
                         (if (> risk-score u500) u120 u100)))
      (adjusted-premium (/ (* base-premium risk-multiplier) u100))
    )
    (ok (if (< adjusted-premium u10000) adjusted-premium u10000))
  )
)

(define-private (calculate-optimal-coverage (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) (err u0)))
      (risk-score (unwrap! (calculate-risk-score pool-id) (err u0)))
      (base-coverage (get max-coverage pool))
      (coverage-multiplier (if (> risk-score u700) u80 
                             (if (> risk-score u500) u90 u110)))
      (adjusted-coverage (/ (* base-coverage coverage-multiplier) u100))
    )
    (ok (if (> adjusted-coverage u100000) adjusted-coverage u100000))
  )
)

(define-private (update-pool-metrics (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) (err u0)))
      (current-metrics (unwrap! (map-get? pool-metrics { pool-id: pool-id }) (err u0)))
      (pool-age (- stacks-block-height (get created-at pool)))
      (claim-frequency (if (> pool-age u0) 
                         (/ (* (get total-claims pool) u1000) pool-age) 
                         u0))
      (avg-claim-amount (if (> (get total-claims pool) u0) 
                          (/ (get total-payouts pool) (get total-claims pool)) 
                          u0))
      (utilization-rate (if (> (get total-funds pool) u0) 
                          (/ (* (get total-payouts pool) u1000) (get total-funds pool)) 
                          u0))
      (liquidity-ratio (if (> (get total-payouts pool) u0) 
                         (/ (* (get total-funds pool) u1000) (get total-payouts pool)) 
                         u1000))
    )
    (map-set pool-metrics
      { pool-id: pool-id }
      {
        claim-frequency: claim-frequency,
        avg-claim-amount: avg-claim-amount,
        approval-rate: (get approval-rate current-metrics),
        utilization-rate: utilization-rate,
        liquidity-ratio: liquidity-ratio
      }
    )
    (ok true)
  )
)

(define-private (should-rebalance (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) (err false)))
      (metrics (unwrap! (map-get? pool-metrics { pool-id: pool-id }) (err false)))
      (pool-age (- stacks-block-height (get created-at pool)))
      (last-rebalance-age (- stacks-block-height (get last-rebalance pool)))
      (risk-score (unwrap! (calculate-risk-score pool-id) (err false)))
      (high-risk (> risk-score u700))
      (high-utilization (> (get utilization-rate metrics) u800))
      (low-liquidity (< (get liquidity-ratio metrics) u300))
      (cooldown-passed (> last-rebalance-age (var-get rebalance-cooldown)))
      (pool-mature (> pool-age (var-get min-pool-age)))
      (sufficient-activity (> (get total-claims pool) u2))
    )
    (ok (and pool-mature 
             (and sufficient-activity 
                  (and cooldown-passed 
                       (or high-risk (or high-utilization low-liquidity))))))
  )
)

(define-public (trigger-rebalance (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (should-rebalance-result (unwrap! (should-rebalance pool-id) ERR_INSUFFICIENT_ACTIVITY))
      (pool-age (- stacks-block-height (get created-at pool)))
      (last-rebalance-age (- stacks-block-height (get last-rebalance pool)))
    )
    (asserts! (get active pool) ERR_POOL_NOT_FOUND)
    (asserts! (> pool-age (var-get min-pool-age)) ERR_POOL_TOO_YOUNG)
    (asserts! (> last-rebalance-age (var-get rebalance-cooldown)) ERR_REBALANCE_TOO_FREQUENT)
    (asserts! (> (get total-claims pool) u2) ERR_INSUFFICIENT_ACTIVITY)
    (asserts! should-rebalance-result ERR_INSUFFICIENT_ACTIVITY)
    (try! (update-pool-metrics pool-id))
    (let
      (
        (old-premium (get premium-rate pool))
        (old-coverage (get max-coverage pool))
        (new-premium (unwrap! (calculate-optimal-premium pool-id) ERR_INVALID_RISK_SCORE))
        (new-coverage (unwrap! (calculate-optimal-coverage pool-id) ERR_INVALID_RISK_SCORE))
        (risk-score (unwrap! (calculate-risk-score pool-id) ERR_INVALID_RISK_SCORE))
        (rebalance-id (+ (get total-claims pool) u1))
        (trigger-reason (if (> risk-score u700) "high-risk" "optimization"))
      )
      (map-set pools
        { pool-id: pool-id }
        (merge pool {
          premium-rate: new-premium,
          max-coverage: new-coverage,
          last-rebalance: stacks-block-height,
          risk-score: risk-score,
          performance-score: (- u1000 (/ risk-score u1))
        })
      )
      (map-set rebalance-history
        { pool-id: pool-id, rebalance-id: rebalance-id }
        {
          old-premium-rate: old-premium,
          new-premium-rate: new-premium,
          old-max-coverage: old-coverage,
          new-max-coverage: new-coverage,
          trigger-reason: trigger-reason,
          executed-at: stacks-block-height
        }
      )
      (ok {
        old-premium: old-premium,
        new-premium: new-premium,
        old-coverage: old-coverage,
        new-coverage: new-coverage,
        risk-score: risk-score
      })
    )
  )
)

(define-public (auto-rebalance-check (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (should-rebalance-result (unwrap! (should-rebalance pool-id) ERR_INSUFFICIENT_ACTIVITY))
    )
    (asserts! (get active pool) ERR_POOL_NOT_FOUND)
    (if should-rebalance-result
      (trigger-rebalance pool-id)
      (ok {
        old-premium: u0,
        new-premium: u0,
        old-coverage: u0,
        new-coverage: u0,
        risk-score: u0
      })
    )
  )
)

(define-read-only (get-pool-metrics (pool-id uint))
  (map-get? pool-metrics { pool-id: pool-id })
)

(define-read-only (get-rebalance-history (pool-id uint) (rebalance-id uint))
  (map-get? rebalance-history { pool-id: pool-id, rebalance-id: rebalance-id })
)

(define-read-only (get-pool-risk-score (pool-id uint))
  (match (calculate-risk-score pool-id)
    success (ok success)
    error (err error)
  )
)

(define-read-only (check-rebalance-needed (pool-id uint))
  (match (should-rebalance pool-id)
    success (ok success)
    error (err error)
  )
)

(define-read-only (get-optimal-parameters (pool-id uint))
  (let
    (
      (optimal-premium (unwrap! (calculate-optimal-premium pool-id) (err u0)))
      (optimal-coverage (unwrap! (calculate-optimal-coverage pool-id) (err u0)))
      (risk-score (unwrap! (calculate-risk-score pool-id) (err u0)))
    )
    (ok {
      optimal-premium: optimal-premium,
      optimal-coverage: optimal-coverage,
      risk-score: risk-score
    })
  )
)

(define-public (set-rebalance-parameters (new-cooldown uint) (new-min-age uint) (new-risk-factor uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> new-cooldown u0) ERR_INVALID_AMOUNT)
    (asserts! (> new-min-age u0) ERR_INVALID_AMOUNT)
    (asserts! (> new-risk-factor u0) ERR_INVALID_AMOUNT)
    (var-set rebalance-cooldown new-cooldown)
    (var-set min-pool-age new-min-age)
    (var-set risk-adjustment-factor new-risk-factor)
    (ok { cooldown: new-cooldown, min-age: new-min-age, risk-factor: new-risk-factor })
  )
)

(define-read-only (get-delegation (pool-id uint) (delegator principal))
  (map-get? delegations { pool-id: pool-id, delegator: delegator })
)

(define-read-only (get-delegate-stats (pool-id uint) (delegate principal))
  (map-get? delegate-stats { pool-id: pool-id, delegate: delegate })
)

(define-read-only (get-delegate-registration (pool-id uint) (delegate principal))
  (map-get? delegate-registrations { pool-id: pool-id, delegate: delegate })
)

(define-read-only (is-qualified-delegate (pool-id uint) (delegate principal))
  (match (map-get? delegate-registrations { pool-id: pool-id, delegate: delegate })
    registration (and (get active registration) (get min-stake-met registration))
    false
  )
)

(define-read-only (get-delegator-voting-power (pool-id uint) (delegator principal))
  (match (map-get? delegations { pool-id: pool-id, delegator: delegator })
    delegation (if (get active delegation) (get vote-power delegation) u0)
    u0
  )
)

(define-read-only (get-delegate-total-power (pool-id uint) (delegate principal))
  (match (map-get? delegate-stats { pool-id: pool-id, delegate: delegate })
    stats (get total-delegated-power stats)
    u0
  )
)

(define-public (set-delegation-parameters (new-cooldown uint) (new-min-stake uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> new-cooldown u0) ERR_INVALID_AMOUNT)
    (asserts! (> new-min-stake u0) ERR_INVALID_AMOUNT)
    (var-set delegation-cooldown new-cooldown)
    (var-set min-delegate-stake new-min-stake)
    (ok { cooldown: new-cooldown, min-stake: new-min-stake })
  )
)


