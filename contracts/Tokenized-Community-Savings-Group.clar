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

(define-data-var rosca-id uint u0)
(define-data-var contribution-amount uint u0)
(define-data-var max-members uint u0)
(define-data-var current-round uint u0)
(define-data-var total-members uint u0)
(define-data-var rosca-active bool false)
(define-data-var round-pool uint u0)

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
