
;; title: credit-union-membership
;; version: 1.0.0
;; summary: Credit Union Membership Services - Member-owned financial cooperative platform
;; description: Manages credit union membership, voting rights, dividend distribution, and shared services coordination

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-MEMBER-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-MEMBER (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-VOTING-CLOSED (err u107))
(define-constant MIN-SHARE-AMOUNT u1000000) ;; 1 STX minimum

;; data vars
(define-data-var next-member-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var total-dividend-pool uint u0)
(define-data-var dividend-per-share uint u0)

;; data maps
(define-map members
  { member-id: uint }
  {
    wallet: principal,
    shares: uint,
    join-date: uint,
    active: bool,
    dividend-claimed: uint
  }
)

(define-map member-lookup
  { wallet: principal }
  { member-id: uint }
)

(define-map proposals
  { proposal-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposer: principal,
    votes-for: uint,
    votes-against: uint,
    voting-end-block: uint,
    executed: bool
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, shares-used: uint }
)

;; public functions

;; Join the credit union as a member
(define-public (join-credit-union (share-amount uint))
  (let
    (
      (member-id (var-get next-member-id))
      (current-block stacks-block-height)
    )
    (asserts! (>= share-amount MIN-SHARE-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (is-none (map-get? member-lookup { wallet: tx-sender })) ERR-ALREADY-MEMBER)
    
    ;; Transfer share amount to contract
    (try! (stx-transfer? share-amount tx-sender (as-contract tx-sender)))
    
    ;; Create member record
    (map-set members
      { member-id: member-id }
      {
        wallet: tx-sender,
        shares: share-amount,
        join-date: current-block,
        active: true,
        dividend-claimed: u0
      }
    )
    
    ;; Create lookup record
    (map-set member-lookup
      { wallet: tx-sender }
      { member-id: member-id }
    )
    
    ;; Increment member ID
    (var-set next-member-id (+ member-id u1))
    
    (ok member-id)
  )
)

;; Purchase additional shares
(define-public (purchase-shares (additional-amount uint))
  (let
    (
      (member-lookup-data (unwrap! (map-get? member-lookup { wallet: tx-sender }) ERR-MEMBER-NOT-FOUND))
      (member-id (get member-id member-lookup-data))
      (member-data (unwrap! (map-get? members { member-id: member-id }) ERR-MEMBER-NOT-FOUND))
      (current-shares (get shares member-data))
    )
    (asserts! (> additional-amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer additional amount to contract
    (try! (stx-transfer? additional-amount tx-sender (as-contract tx-sender)))
    
    ;; Update member shares
    (map-set members
      { member-id: member-id }
      (merge member-data { shares: (+ current-shares additional-amount) })
    )
    
    (ok (+ current-shares additional-amount))
  )
)

;; Create a proposal for voting
(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (voting-duration uint))
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (voting-end (+ stacks-block-height voting-duration))
    )
    ;; Only members can create proposals
    (asserts! (is-some (map-get? member-lookup { wallet: tx-sender })) ERR-MEMBER-NOT-FOUND)
    
    ;; Create proposal
    (map-set proposals
      { proposal-id: proposal-id }
      {
        title: title,
        description: description,
        proposer: tx-sender,
        votes-for: u0,
        votes-against: u0,
        voting-end-block: voting-end,
        executed: false
      }
    )
    
    ;; Increment proposal ID
    (var-set next-proposal-id (+ proposal-id u1))
    
    (ok proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (support bool))
  (let
    (
      (member-data (unwrap! (get-member-by-wallet tx-sender) ERR-MEMBER-NOT-FOUND))
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
      (member-shares (get shares member-data))
    )
    ;; Check if voting is still open
    (asserts! (<= stacks-block-height (get voting-end-block proposal)) ERR-VOTING-CLOSED)
    
    ;; Check if already voted
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender })) ERR-ALREADY-VOTED)
    
    ;; Record vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: support, shares-used: member-shares }
    )
    
    ;; Update proposal vote counts
    (if support
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-for: (+ (get votes-for proposal) member-shares) })
      )
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-against: (+ (get votes-against proposal) member-shares) })
      )
    )
    
    (ok true)
  )
)

;; Distribute dividends to the pool (only owner)
(define-public (distribute-dividends (amount uint))
  (let
    (
      (total-shares (get-total-active-shares))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer dividend amount to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Add to dividend pool
    (var-set total-dividend-pool (+ (var-get total-dividend-pool) amount))
    
    ;; Calculate dividend per share based on total active shares
    (if (> total-shares u0)
      (var-set dividend-per-share (/ (var-get total-dividend-pool) total-shares))
      true
    )
    
    (ok true)
  )
)

;; Claim dividends
(define-public (claim-dividends)
  (let
    (
      (member-lookup-data (unwrap! (map-get? member-lookup { wallet: tx-sender }) ERR-MEMBER-NOT-FOUND))
      (member-id (get member-id member-lookup-data))
      (member-data (unwrap! (map-get? members { member-id: member-id }) ERR-MEMBER-NOT-FOUND))
      (member-shares (get shares member-data))
      (already-claimed (get dividend-claimed member-data))
      (dividend-rate (var-get dividend-per-share))
      (total-dividend (/ (* member-shares dividend-rate) u1000000))
      (claimable-amount (- total-dividend already-claimed))
    )
    (asserts! (> claimable-amount u0) ERR-INSUFFICIENT-BALANCE)
    
    ;; Transfer dividend to member
    (try! (as-contract (stx-transfer? claimable-amount tx-sender (get wallet member-data))))
    
    ;; Update claimed amount
    (map-set members
      { member-id: member-id }
      (merge member-data { dividend-claimed: total-dividend })
    )
    
    (ok claimable-amount)
  )
)

;; read only functions

;; Get member information by wallet
(define-read-only (get-member-by-wallet (wallet principal))
  (match (map-get? member-lookup { wallet: wallet })
    lookup-data (map-get? members { member-id: (get member-id lookup-data) })
    none
  )
)

;; Get member information by ID
(define-read-only (get-member-by-id (member-id uint))
  (map-get? members { member-id: member-id })
)

;; Get proposal information
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

;; Get vote information
(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get total active shares in the system
(define-read-only (get-total-active-shares)
  (fold calculate-total-shares (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20) u0)
)

;; Get dividend information
(define-read-only (get-dividend-info)
  {
    total-pool: (var-get total-dividend-pool),
    per-share: (var-get dividend-per-share),
    total-shares: (get-total-active-shares)
  }
)

;; Get member dividend status
(define-read-only (get-member-dividend-status (wallet principal))
  (match (get-member-by-wallet wallet)
    member-data (some {
      shares: (get shares member-data),
      claimed: (get dividend-claimed member-data),
      available: (let
        (
          (total-dividend (/ (* (get shares member-data) (var-get dividend-per-share)) u1000000))
        )
        (if (> total-dividend (get dividend-claimed member-data))
          (- total-dividend (get dividend-claimed member-data))
          u0
        )
      )
    })
    none
  )
)

;; Get contract stats
(define-read-only (get-contract-stats)
  {
    total-members: (- (var-get next-member-id) u1),
    total-proposals: (- (var-get next-proposal-id) u1),
    total-dividend-pool: (var-get total-dividend-pool),
    total-active-shares: (get-total-active-shares)
  }
)

;; private functions

;; Helper function to calculate total active shares
(define-private (calculate-total-shares (member-id uint) (total uint))
  (match (map-get? members { member-id: member-id })
    member-data (if (get active member-data)
      (+ total (get shares member-data))
      total
    )
    total
  )
)

