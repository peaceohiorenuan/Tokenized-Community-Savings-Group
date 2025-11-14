(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ALREADY_MEMBER (err u101))
(define-constant ERR_NOT_MEMBER (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_ROUND_NOT_ACTIVE (err u104))
(define-constant ERR_ALREADY_CONTRIBUTED (err u105))
(define-constant ERR_INSUFFICIENT_BALANCE (err u106))
(define-constant ERR_ROUND_NOT_COMPLETE (err u107))
(define-constant ERR_INVALID_RECIPIENT (err u108))
(define-constant ERR_ROSCA_NOT_ACTIVE (err u109))
(define-constant ERR_MAX_MEMBERS_REACHED (err u110))


(define-constant CREDIT_SCORE_PRECISION u100)
(define-constant MAX_CREDIT_SCORE u1000)
(define-constant MIN_CREDIT_SCORE u0)

(define-constant ERR_PENALTY_ALREADY_SET (err u115))
(define-constant ERR_INVALID_PENALTY_RATE (err u116))

(define-constant ERR_INSTALLMENT_OVERPAY (err u118))
(define-constant ERR_INSTALLMENT_UNDERPAY (err u119))
(define-constant MAX_INSTALLMENTS u10)

(define-data-var penalty-rate uint u10)
(define-data-var round-deadline uint u0)
(define-data-var penalty-pool uint u0)

(define-data-var rosca-id uint u0)
(define-data-var contribution-amount uint u0)
(define-data-var max-members uint u0)
(define-data-var current-round uint u0)
(define-data-var total-members uint u0)
(define-data-var rosca-active bool false)
(define-data-var round-pool uint u0)

(define-constant ERR_VOTING_NOT_ACTIVE (err u111))
(define-constant ERR_ALREADY_VOTED (err u112))
(define-constant ERR_INVALID_VOTE_RECIPIENT (err u113))
(define-constant ERR_VOTING_STILL_ACTIVE (err u114))

(define-data-var voting-active bool false)
(define-data-var voting-round uint u0)

(define-map members principal 
  {
    member-id: uint,
    has-received: bool,
    round-received: uint,
    total-contributed: uint,
    active: bool
  }
)

(define-map round-contributions 
  { round: uint, member: principal }
  { contributed: bool, amount: uint }
)

(define-map round-recipients uint principal)

(define-map member-queue uint principal)

(define-public (initialize-rosca (contribution uint) (max-member-count uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (> contribution u0) ERR_INVALID_AMOUNT)
    (asserts! (and (> max-member-count u1) (<= max-member-count u20)) ERR_INVALID_AMOUNT)
    (var-set contribution-amount contribution)
    (var-set max-members max-member-count)
    (var-set current-round u1)
    (var-set rosca-active true)
    (ok true)
  )
)

(define-public (join-rosca)
  (let 
    (
      (current-members (var-get total-members))
      (max-allowed (var-get max-members))
    )
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (is-none (map-get? members tx-sender)) ERR_ALREADY_MEMBER)
    (asserts! (< current-members max-allowed) ERR_MAX_MEMBERS_REACHED)
    (map-set members tx-sender {
      member-id: (+ current-members u1),
      has-received: false,
      round-received: u0,
      total-contributed: u0,
      active: true
    })
    (map-set member-queue (+ current-members u1) tx-sender)
    (var-set total-members (+ current-members u1))
    (ok true)
  )
)

(define-public (contribute)
  (let 
    (
      (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
      (round (var-get current-round))
      (amount (var-get contribution-amount))
      (current-pool (var-get round-pool))
    )
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (get active member-data) ERR_NOT_MEMBER)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? round-contributions { round: round, member: tx-sender })) ERR_ALREADY_CONTRIBUTED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set round-contributions 
      { round: round, member: tx-sender }
      { contributed: true, amount: amount }
    )
    (map-set members tx-sender 
      (merge member-data { total-contributed: (+ (get total-contributed member-data) amount) })
    )
    (var-set round-pool (+ current-pool amount))
    (ok true)
  )
)

(define-public (distribute-round (recipient principal))
  (let 
    (
      (round (var-get current-round))
      (pool-amount (var-get round-pool))
      (member-data (unwrap! (map-get? members recipient) ERR_INVALID_RECIPIENT))
      (total-members-count (var-get total-members))
      (contributions-count (get count (get-round-contributions-count round)))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (get active member-data) ERR_INVALID_RECIPIENT)
    (asserts! (not (get has-received member-data)) ERR_INVALID_RECIPIENT)
    (asserts! (is-eq contributions-count total-members-count) ERR_ROUND_NOT_COMPLETE)
    (asserts! (> pool-amount u0) ERR_INSUFFICIENT_BALANCE)
    (try! (as-contract (stx-transfer? pool-amount tx-sender recipient)))
    (map-set members recipient 
      (merge member-data { 
        has-received: true, 
        round-received: round 
      })
    )
    (map-set round-recipients round recipient)
    (var-set round-pool u0)
    (var-set current-round (+ round u1))
    (ok true)
  )
)
(define-public (end-rosca)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (var-set rosca-active false)
    (ok true)
  )
)

(define-public (emergency-withdraw)
  (let 
    (
      (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
      (contract-balance (stx-get-balance (as-contract tx-sender)))
      (member-share (/ contract-balance (var-get total-members)))
    )
    (asserts! (not (var-get rosca-active)) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (get active member-data) ERR_NOT_MEMBER)
    (asserts! (> member-share u0) ERR_INSUFFICIENT_BALANCE)
    (map-set members tx-sender 
      (merge member-data { active: false })
    )
    (try! (as-contract (stx-transfer? member-share tx-sender tx-sender)))
    (ok true)
  )
)

(define-read-only (get-rosca-info)
  {
    rosca-id: (var-get rosca-id),
    contribution-amount: (var-get contribution-amount),
    max-members: (var-get max-members),
    current-round: (var-get current-round),
    total-members: (var-get total-members),
    rosca-active: (var-get rosca-active),
    round-pool: (var-get round-pool),
    contract-balance: (stx-get-balance (as-contract tx-sender))
  }
)

(define-read-only (get-member-info (member principal))
  (map-get? members member)
)

(define-read-only (get-round-recipient (round uint))
  (map-get? round-recipients round)
)

(define-read-only (get-member-contribution (round uint) (member principal))
  (map-get? round-contributions { round: round, member: member })
)

(define-read-only (get-round-contributions-count (round uint))
  (fold check-contribution-exists (list 
    u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 
    u11 u12 u13 u14 u15 u16 u17 u18 u19 u20
  ) { round: round, count: u0 })
)

(define-private (check-contribution-exists (member-id uint) (data { round: uint, count: uint }))
  (let 
    (
      (member-principal (map-get? member-queue member-id))
      (round (get round data))
      (current-count (get count data))
    )
    (match member-principal
      member 
        (match (map-get? round-contributions { round: round, member: member })
          contribution { round: round, count: (+ current-count u1) }
          { round: round, count: current-count }
        )
      { round: round, count: current-count }
    )
  )
)

(define-read-only (get-member-by-id (member-id uint))
  (map-get? member-queue member-id)
)

(define-read-only (is-round-complete (round uint))
  (let 
    (
      (contributions-count (get count (get-round-contributions-count round)))
      (total-members-count (var-get total-members))
    )
    (is-eq contributions-count total-members-count)
  )
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

(define-map round-votes 
  { round: uint, voter: principal }
  { recipient: principal, timestamp: uint }
)

(define-map vote-tally
  { round: uint, recipient: principal }
  { votes: uint }
)

(define-public (start-voting)
  (let ((round (var-get current-round)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (not (var-get voting-active)) ERR_VOTING_NOT_ACTIVE)
    (asserts! (is-round-complete round) ERR_ROUND_NOT_COMPLETE)
    (var-set voting-active true)
    (var-set voting-round round)
    (ok true)
  )
)

(define-public (vote-for-recipient (recipient principal))
  (let 
    (
      (round (var-get voting-round))
      (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
      (recipient-data (unwrap! (map-get? members recipient) ERR_INVALID_VOTE_RECIPIENT))
      (current-votes (default-to u0 (get votes (map-get? vote-tally { round: round, recipient: recipient }))))
    )
    (asserts! (var-get voting-active) ERR_VOTING_NOT_ACTIVE)
    (asserts! (get active member-data) ERR_NOT_MEMBER)
    (asserts! (get active recipient-data) ERR_INVALID_VOTE_RECIPIENT)
    (asserts! (not (get has-received recipient-data)) ERR_INVALID_VOTE_RECIPIENT)
    (asserts! (is-none (map-get? round-votes { round: round, voter: tx-sender })) ERR_ALREADY_VOTED)
    (map-set round-votes 
      { round: round, voter: tx-sender }
      { recipient: recipient, timestamp: stacks-block-height }
    )
    (map-set vote-tally
      { round: round, recipient: recipient }
      { votes: (+ current-votes u1) }
    )
    (ok true)
  )
)

(define-public (finalize-votes)
  (let 
    (
      (round (var-get voting-round))
      (vote-result (get-vote-winner round))
      (winner (unwrap! (get winner vote-result) ERR_INVALID_RECIPIENT))
      (pool-amount (var-get round-pool))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (var-get voting-active) ERR_VOTING_NOT_ACTIVE)
    (asserts! (> pool-amount u0) ERR_INSUFFICIENT_BALANCE)
    (try! (as-contract (stx-transfer? pool-amount tx-sender winner)))
    (map-set members winner 
      (merge (unwrap-panic (map-get? members winner)) { 
        has-received: true, 
        round-received: round 
      })
    )
    (map-set round-recipients round winner)
    (var-set round-pool u0)
    (var-set current-round (+ round u1))
    (var-set voting-active false)
    (ok true)
  )
)

(define-read-only (get-vote-winner (round uint))
  (fold find-max-votes (list 
    u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 
    u11 u12 u13 u14 u15 u16 u17 u18 u19 u20
  ) { round: round, max-votes: u0, winner: none })
)

(define-private (find-max-votes (member-id uint) (data { round: uint, max-votes: uint, winner: (optional principal) }))
  (let 
    (
      (member-principal (map-get? member-queue member-id))
      (round (get round data))
      (current-max (get max-votes data))
    )
    (match member-principal
      member 
        (let ((votes (default-to u0 (get votes (map-get? vote-tally { round: round, recipient: member })))))
          (if (> votes current-max)
            { round: round, max-votes: votes, winner: (some member) }
            data
          )
        )
      data
    )
  )
)

(define-read-only (get-voting-status)
  {
    voting-active: (var-get voting-active),
    voting-round: (var-get voting-round)
  }
)

(define-read-only (get-member-vote (round uint) (voter principal))
  (map-get? round-votes { round: round, voter: voter })
)

(define-read-only (get-vote-count (round uint) (recipient principal))
  (default-to u0 (get votes (map-get? vote-tally { round: round, recipient: recipient })))
)

(define-map member-credit-history principal 
  {
    total-roscas: uint,
    completed-roscas: uint,
    on-time-contributions: uint,
    total-contributions-due: uint,
    votes-cast: uint,
    votes-eligible: uint,
    current-score: uint
  }
)

(define-private (update-member-credit-score (member principal))
  (let 
    (
      (credit-data (default-to 
        { 
          total-roscas: u0, 
          completed-roscas: u0, 
          on-time-contributions: u0, 
          total-contributions-due: u0, 
          votes-cast: u0, 
          votes-eligible: u0, 
          current-score: u500 
        } 
        (map-get? member-credit-history member)
      ))
      (contribution-rate (if (> (get total-contributions-due credit-data) u0)
        (/ (* (get on-time-contributions credit-data) CREDIT_SCORE_PRECISION) (get total-contributions-due credit-data))
        CREDIT_SCORE_PRECISION))
      (voting-rate (if (> (get votes-eligible credit-data) u0)
        (/ (* (get votes-cast credit-data) CREDIT_SCORE_PRECISION) (get votes-eligible credit-data))
        CREDIT_SCORE_PRECISION))
      (completion-rate (if (> (get total-roscas credit-data) u0)
        (/ (* (get completed-roscas credit-data) CREDIT_SCORE_PRECISION) (get total-roscas credit-data))
        CREDIT_SCORE_PRECISION))
      (weighted-score (/ (+ (* contribution-rate u5) (* voting-rate u3) (* completion-rate u2)) u10))
      (final-score (/ (* weighted-score MAX_CREDIT_SCORE) CREDIT_SCORE_PRECISION))
    )
    (map-set member-credit-history member 
      (merge credit-data { current-score: final-score })
    )
  )
)

(define-public (record-contribution-credit (member principal))
  (let 
    (
      (credit-data (default-to 
        { 
          total-roscas: u0, 
          completed-roscas: u0, 
          on-time-contributions: u0, 
          total-contributions-due: u0, 
          votes-cast: u0, 
          votes-eligible: u0, 
          current-score: u500 
        } 
        (map-get? member-credit-history member)
      ))
    )
    (map-set member-credit-history member 
      (merge credit-data { 
        on-time-contributions: (+ (get on-time-contributions credit-data) u1),
        total-contributions-due: (+ (get total-contributions-due credit-data) u1)
      })
    )
    (update-member-credit-score member)
    (ok true)
  )
)

(define-read-only (get-member-credit-score (member principal))
  (get current-score (default-to 
    { 
      total-roscas: u0, 
      completed-roscas: u0, 
      on-time-contributions: u0, 
      total-contributions-due: u0, 
      votes-cast: u0, 
      votes-eligible: u0, 
      current-score: u500 
    } 
    (map-get? member-credit-history member)
  ))
)

(define-read-only (get-member-credit-details (member principal))
  (map-get? member-credit-history member)
)


(define-map round-deadlines uint uint)
(define-map member-penalties 
  { round: uint, member: principal }
  { penalty-amount: uint, contribution-block: uint }
)

(define-public (set-penalty-system (penalty-percent uint) (blocks-per-round uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= penalty-percent u50) ERR_INVALID_PENALTY_RATE)
    (asserts! (and (> blocks-per-round u0) (<= blocks-per-round u1000)) ERR_INVALID_PENALTY_RATE)
    (var-set penalty-rate penalty-percent)
    (var-set round-deadline blocks-per-round)
    (ok true)
  )
)

(define-public (contribute-with-penalty-check)
  (let 
    (
      (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
      (round (var-get current-round))
      (amount (var-get contribution-amount))
      (current-pool (var-get round-pool))
      (deadline (default-to u0 (map-get? round-deadlines round)))
      (current-block stacks-block-height)
      (penalty-percent (var-get penalty-rate))
    )
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (get active member-data) ERR_NOT_MEMBER)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? round-contributions { round: round, member: tx-sender })) ERR_ALREADY_CONTRIBUTED)
    (if (is-eq deadline u0)
      (map-set round-deadlines round (+ current-block (var-get round-deadline)))
      true
    )
    (let 
      (
        (is-late (> current-block (default-to u0 (map-get? round-deadlines round))))
        (penalty-amount (if is-late (/ (* amount penalty-percent) u100) u0))
        (net-contribution (- amount penalty-amount))
      )
      (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
      (map-set round-contributions 
        { round: round, member: tx-sender }
        { contributed: true, amount: net-contribution }
      )
      (map-set members tx-sender 
        (merge member-data { total-contributed: (+ (get total-contributed member-data) net-contribution) })
      )
      (if (> penalty-amount u0)
        (begin
          (map-set member-penalties
            { round: round, member: tx-sender }
            { penalty-amount: penalty-amount, contribution-block: current-block }
          )
          (var-set penalty-pool (+ (var-get penalty-pool) penalty-amount))
        )
        true
      )
      (var-set round-pool (+ current-pool net-contribution))
      (ok true)
    )
  )
)

(define-public (distribute-with-bonus (recipient principal))
  (let 
    (
      (round (var-get current-round))
      (pool-amount (var-get round-pool))
      (penalties (var-get penalty-pool))
      (member-data (unwrap! (map-get? members recipient) ERR_INVALID_RECIPIENT))
      (total-members-count (var-get total-members))
      (on-time-members (get count (get-on-time-contributors-count round)))
      (bonus-per-member (if (> on-time-members u0) (/ penalties on-time-members) u0))
      (recipient-penalty (get penalty-amount (default-to { penalty-amount: u0, contribution-block: u0 } 
        (map-get? member-penalties { round: round, member: recipient }))))
      (final-amount (if (is-eq recipient-penalty u0) 
        (+ pool-amount bonus-per-member) 
        pool-amount))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (get active member-data) ERR_INVALID_RECIPIENT)
    (asserts! (not (get has-received member-data)) ERR_INVALID_RECIPIENT)
    (try! (as-contract (stx-transfer? final-amount tx-sender recipient)))
    (map-set members recipient 
      (merge member-data { 
        has-received: true, 
        round-received: round 
      })
    )
    (map-set round-recipients round recipient)
    (var-set round-pool u0)
    (var-set penalty-pool u0)
    (var-set current-round (+ round u1))
    (ok true)
  )
)

(define-private (get-on-time-contributors-count (round uint))
  (fold count-on-time-contributors (list 
    u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 
    u11 u12 u13 u14 u15 u16 u17 u18 u19 u20
  ) { round: round, count: u0 })
)

(define-private (count-on-time-contributors (member-id uint) (data { round: uint, count: uint }))
  (let 
    (
      (member-principal (map-get? member-queue member-id))
      (round (get round data))
      (current-count (get count data))
    )
    (match member-principal
      member 
        (if (is-none (map-get? member-penalties { round: round, member: member }))
          { round: round, count: (+ current-count u1) }
          data
        )
      data
    )
  )
)

(define-read-only (get-penalty-info)
  {
    penalty-rate: (var-get penalty-rate),
    round-deadline-blocks: (var-get round-deadline),
    penalty-pool: (var-get penalty-pool)
  }
)

(define-read-only (get-member-penalty (round uint) (member principal))
  (map-get? member-penalties { round: round, member: member })
)

(define-read-only (get-round-deadline (round uint))
  (map-get? round-deadlines round)
)

(define-constant ERR_STREAK_NOT_FOUND (err u117))

(define-map member-streaks principal
  {
    current-streak: uint,
    longest-streak: uint,
    last-contribution-block: uint,
    total-streak-bonuses: uint
  }
)

(define-constant STREAK_TIER_1 u3)
(define-constant STREAK_TIER_2 u6)
(define-constant STREAK_TIER_3 u10)
(define-constant MULTIPLIER_BASE u100)
(define-constant MULTIPLIER_TIER_1 u110)
(define-constant MULTIPLIER_TIER_2 u125)
(define-constant MULTIPLIER_TIER_3 u150)

(define-private (calculate-streak-multiplier (streak uint))
  (if (>= streak STREAK_TIER_3)
    MULTIPLIER_TIER_3
    (if (>= streak STREAK_TIER_2)
      MULTIPLIER_TIER_2
      (if (>= streak STREAK_TIER_1)
        MULTIPLIER_TIER_1
        MULTIPLIER_BASE
      )
    )
  )
)

(define-public (contribute-with-streak-bonus)
  (let
    (
      (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
      (round (var-get current-round))
      (amount (var-get contribution-amount))
      (current-pool (var-get round-pool))
      (streak-data (default-to
        { current-streak: u0, longest-streak: u0, last-contribution-block: u0, total-streak-bonuses: u0 }
        (map-get? member-streaks tx-sender)))
      (new-streak (+ (get current-streak streak-data) u1))
      (new-longest (if (> new-streak (get longest-streak streak-data)) new-streak (get longest-streak streak-data)))
    )
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (get active member-data) ERR_NOT_MEMBER)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? round-contributions { round: round, member: tx-sender })) ERR_ALREADY_CONTRIBUTED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set round-contributions
      { round: round, member: tx-sender }
      { contributed: true, amount: amount }
    )
    (map-set members tx-sender
      (merge member-data { total-contributed: (+ (get total-contributed member-data) amount) })
    )
    (map-set member-streaks tx-sender
      {
        current-streak: new-streak,
        longest-streak: new-longest,
        last-contribution-block: stacks-block-height,
        total-streak-bonuses: (get total-streak-bonuses streak-data)
      }
    )
    (var-set round-pool (+ current-pool amount))
    (ok true)
  )
)

(define-read-only (get-member-streak (member principal))
  (map-get? member-streaks member)
)

(define-read-only (get-streak-bonus-preview (member principal))
  (let
    (
      (streak-data (map-get? member-streaks member))
    )
    (match streak-data
      data
        (ok {
          current-streak: (get current-streak data),
          multiplier: (calculate-streak-multiplier (get current-streak data)),
          bonus-percentage: (- (calculate-streak-multiplier (get current-streak data)) MULTIPLIER_BASE)
        })
      ERR_STREAK_NOT_FOUND
    )
  )
)

(define-map member-installments
  { round: uint, member: principal }
  { 
    total-paid: uint,
    payment-count: uint,
    fully-paid: bool,
    first-payment-block: uint,
    last-payment-block: uint
  }
)

(define-public (contribute-installment (installment-amount uint))
  (let
    (
      (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
      (round (var-get current-round))
      (required-amount (var-get contribution-amount))
      (current-pool (var-get round-pool))
      (installment-data (default-to
        { total-paid: u0, payment-count: u0, fully-paid: false, first-payment-block: u0, last-payment-block: u0 }
        (map-get? member-installments { round: round, member: tx-sender })))
      (new-total (+ (get total-paid installment-data) installment-amount))
      (new-payment-count (+ (get payment-count installment-data) u1))
    )
    (asserts! (var-get rosca-active) ERR_ROSCA_NOT_ACTIVE)
    (asserts! (get active member-data) ERR_NOT_MEMBER)
    (asserts! (> installment-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (<= new-total required-amount) ERR_INSTALLMENT_OVERPAY)
    (asserts! (<= new-payment-count MAX_INSTALLMENTS) ERR_INSTALLMENT_OVERPAY)
    (asserts! (not (get fully-paid installment-data)) ERR_ALREADY_CONTRIBUTED)
    (try! (stx-transfer? installment-amount tx-sender (as-contract tx-sender)))
    (let
      (
        (is-complete (is-eq new-total required-amount))
        (first-block (if (is-eq (get first-payment-block installment-data) u0)
          stacks-block-height
          (get first-payment-block installment-data)))
      )
      (map-set member-installments
        { round: round, member: tx-sender }
        {
          total-paid: new-total,
          payment-count: new-payment-count,
          fully-paid: is-complete,
          first-payment-block: first-block,
          last-payment-block: stacks-block-height
        }
      )
      (if is-complete
        (begin
          (map-set round-contributions
            { round: round, member: tx-sender }
            { contributed: true, amount: required-amount }
          )
          (map-set members tx-sender
            (merge member-data { total-contributed: (+ (get total-contributed member-data) required-amount) })
          )
        )
        true
      )
      (var-set round-pool (+ current-pool installment-amount))
      (ok is-complete)
    )
  )
)

(define-read-only (get-installment-progress (round uint) (member principal))
  (map-get? member-installments { round: round, member: member })
)

(define-read-only (get-remaining-balance (round uint) (member principal))
  (let
    (
      (required (var-get contribution-amount))
      (installment-data (map-get? member-installments { round: round, member: member }))
    )
    (match installment-data
      data (ok (- required (get total-paid data)))
      (ok required)
    )
  )
)