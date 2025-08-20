;; Decentralized Health Insurance Contract
;; A mutual insurance system with transparent claim processing

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-MEMBER-NOT-FOUND (err u103))
(define-constant ERR-CLAIM-NOT-FOUND (err u104))
(define-constant ERR-CLAIM-ALREADY-EXISTS (err u105))
(define-constant ERR-VOTING-ENDED (err u106))
(define-constant ERR-INVALID-VOTE (err u107))
(define-constant ERR-CLAIM-NOT-APPROVED (err u108))
(define-constant ERR-ALREADY-VOTED (err u109))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-PREMIUM u100000) ;; 0.1 STX in microSTX
(define-constant VOTING-PERIOD u144) ;; ~24 hours in blocks
(define-constant APPROVAL-THRESHOLD u60) ;; 60% approval needed

;; Data variables
(define-data-var total-pool-balance uint u0)
(define-data-var next-claim-id uint u1)
(define-data-var total-members uint u0)

;; Member structure
(define-map members
  principal
  {
    premium-paid: uint,
    join-block: uint,
    active: bool,
    claims-count: uint
  }
)

;; Claims structure
(define-map claims
  uint
  {
    claimant: principal,
    amount: uint,
    description: (string-ascii 256),
    evidence-hash: (buff 32),
    submit-block: uint,
    voting-end-block: uint,
    votes-for: uint,
    votes-against: uint,
    total-voters: uint,
    approved: bool,
    processed: bool
  }
)

;; Voting tracking
(define-map claim-votes
  { claim-id: uint, voter: principal }
  { vote: bool, weight: uint }
)

;; Premium payments tracking
(define-map premium-payments
  { member: principal, block-height: uint }
  uint
)

;; Read-only functions

(define-read-only (get-pool-balance)
  (var-get total-pool-balance)
)

(define-read-only (get-member-info (member principal))
  (map-get? members member)
)

(define-read-only (get-claim-info (claim-id uint))
  (map-get? claims claim-id)
)

(define-read-only (get-total-members)
  (var-get total-members)
)

(define-read-only (is-member-active (member principal))
  (match (map-get? members member)
    member-data (get active member-data)
    false
  )
)

(define-read-only (get-voting-power (member principal))
  (match (map-get? members member)
    member-data 
      (if (get active member-data)
        (+ u1 (/ (get premium-paid member-data) u1000000)) ;; Base vote + premium-based weight
        u0
      )
    u0
  )
)

(define-read-only (has-voted (claim-id uint) (voter principal))
  (is-some (map-get? claim-votes { claim-id: claim-id, voter: voter }))
)

;; Public functions

;; Join insurance pool by paying premium
(define-public (join-insurance (premium-amount uint))
  (let (
    (sender tx-sender)
    (existing-member (map-get? members sender))
  )
    (asserts! (>= premium-amount MIN-PREMIUM) ERR-INVALID-AMOUNT)
    
    (match existing-member
      member-data
        ;; Existing member renewing
        (begin
          (try! (stx-transfer? premium-amount sender (as-contract tx-sender)))
          (map-set members sender
            (merge member-data {
              premium-paid: (+ (get premium-paid member-data) premium-amount),
              active: true
            })
          )
          (var-set total-pool-balance (+ (var-get total-pool-balance) premium-amount))
          (ok "Premium renewed successfully")
        )
      ;; New member
      (begin
        (try! (stx-transfer? premium-amount sender (as-contract tx-sender)))
        (map-set members sender {
          premium-paid: premium-amount,
          join-block: block-height,
          active: true,
          claims-count: u0
        })
        (var-set total-pool-balance (+ (var-get total-pool-balance) premium-amount))
        (var-set total-members (+ (var-get total-members) u1))
        (ok "Joined insurance pool successfully")
      )
    )
  )
)

;; Submit a claim
(define-public (submit-claim (amount uint) (description (string-ascii 256)) (evidence-hash (buff 32)))
  (let (
    (sender tx-sender)
    (claim-id (var-get next-claim-id))
  )
    (asserts! (is-member-active sender) ERR-MEMBER-NOT-FOUND)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= amount (var-get total-pool-balance)) ERR-INSUFFICIENT-BALANCE)
    
    (map-set claims claim-id {
      claimant: sender,
      amount: amount,
      description: description,
      evidence-hash: evidence-hash,
      submit-block: block-height,
      voting-end-block: (+ block-height VOTING-PERIOD),
      votes-for: u0,
      votes-against: u0,
      total-voters: u0,
      approved: false,
      processed: false
    })
    
    ;; Update member claims count
    (match (map-get? members sender)
      member-data
        (map-set members sender
          (merge member-data { claims-count: (+ (get claims-count member-data) u1) })
        )
      false ;; This shouldn't happen due to active member check
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

;; Vote on a claim
(define-public (vote-on-claim (claim-id uint) (vote-for bool))
  (let (
    (sender tx-sender)
    (voting-power (get-voting-power sender))
    (claim-data (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND))
  )
    (asserts! (> voting-power u0) ERR-UNAUTHORIZED)
    (asserts! (<= block-height (get voting-end-block claim-data)) ERR-VOTING-ENDED)
    (asserts! (not (has-voted claim-id sender)) ERR-ALREADY-VOTED)
    
    ;; Record the vote
    (map-set claim-votes
      { claim-id: claim-id, voter: sender }
      { vote: vote-for, weight: voting-power }
    )
    
    ;; Update claim vote counts
    (if vote-for
      (map-set claims claim-id
        (merge claim-data {
          votes-for: (+ (get votes-for claim-data) voting-power),
          total-voters: (+ (get total-voters claim-data) u1)
        })
      )
      (map-set claims claim-id
        (merge claim-data {
          votes-against: (+ (get votes-against claim-data) voting-power),
          total-voters: (+ (get total-voters claim-data) u1)
        })
      )
    )
    
    (ok "Vote recorded successfully")
  )
)

;; Process claim after voting period
(define-public (process-claim (claim-id uint))
  (let (
    (claim-data (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND))
    (total-votes (+ (get votes-for claim-data) (get votes-against claim-data)))
    (approval-percentage (if (> total-votes u0) 
                           (* (get votes-for claim-data) u100) 
                           u0))
  )
    (asserts! (> block-height (get voting-end-block claim-data)) ERR-VOTING-ENDED)
    (asserts! (not (get processed claim-data)) ERR-CLAIM-NOT-FOUND)
    
    (let (
      (is-approved (>= approval-percentage (* APPROVAL-THRESHOLD total-votes)))
    )
      ;; Update claim status
      (map-set claims claim-id
        (merge claim-data {
          approved: is-approved,
          processed: true
        })
      )
      
      ;; If approved, transfer funds to claimant
      (if is-approved
        (begin
          (asserts! (>= (var-get total-pool-balance) (get amount claim-data)) ERR-INSUFFICIENT-BALANCE)
          (try! (as-contract (stx-transfer? (get amount claim-data) tx-sender (get claimant claim-data))))
          (var-set total-pool-balance (- (var-get total-pool-balance) (get amount claim-data)))
          (ok "Claim approved and payment processed")
        )
        (ok "Claim rejected")
      )
    )
  )
)

;; Emergency withdrawal (only contract owner)
(define-public (emergency-withdrawal (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (<= amount (var-get total-pool-balance)) ERR-INSUFFICIENT-BALANCE)
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
    (var-set total-pool-balance (- (var-get total-pool-balance) amount))
    (ok "Emergency withdrawal completed")
  )
)

;; Update member status (deactivate for non-payment)
(define-public (update-member-status (member principal) (active bool))
  (let (
    (member-data (unwrap! (map-get? members member) ERR-MEMBER-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set members member (merge member-data { active: active }))
    (ok "Member status updated")
  )
)

;; Get claim voting results
(define-read-only (get-claim-results (claim-id uint))
  (match (map-get? claims claim-id)
    claim-data
      (let (
        (total-votes (+ (get votes-for claim-data) (get votes-against claim-data)))
        (approval-rate (if (> total-votes u0)
                        (/ (* (get votes-for claim-data) u100) total-votes)
                        u0))
      )
        (some {
          votes-for: (get votes-for claim-data),
          votes-against: (get votes-against claim-data),
          total-voters: (get total-voters claim-data),
          approval-rate: approval-rate,
          approved: (get approved claim-data),
          processed: (get processed claim-data)
        })
      )
    none
  )
)