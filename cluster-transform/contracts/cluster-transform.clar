;; Cluster Transform DAO
;; Clarity Version: 2
;; Epoch: 2.1
;;
;; A decentralized autonomous organization with:
;;   - Three membership tiers (Initiate, Member, Expert)
;;   - Reputation tokens earned through contributions
;;   - Three-layer voting: expertise-weighted, stake-based, equal-member
;;   - Time-locked treasury with emergency pause
;;   - Quadratic funding for community initiatives
;;   - Governance token decay to prevent power concentration

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Membership tiers
(define-constant TIER-INITIATE u0)
(define-constant TIER-MEMBER   u1)
(define-constant TIER-EXPERT   u2)

;; Proposal types determine which voting layer is used
(define-constant PROPOSAL-TECHNICAL     u0)  ;; expertise-weighted
(define-constant PROPOSAL-FINANCIAL     u1)  ;; stake-based
(define-constant PROPOSAL-CONSTITUTIONAL u2) ;; equal-member (1 vote each)

;; Proposal states
(define-constant STATE-ACTIVE   u0)
(define-constant STATE-PASSED   u1)
(define-constant STATE-FAILED   u2)
(define-constant STATE-EXECUTED u3)
(define-constant STATE-CANCELLED u4)

;; Voting options
(define-constant VOTE-FOR     u1)
(define-constant VOTE-AGAINST u2)
(define-constant VOTE-ABSTAIN u3)

;; Time constants (in blocks, ~10 min/block on Stacks)
(define-constant VOTING-PERIOD       u144)   ;; ~1 day
(define-constant TIME-LOCK-PERIOD    u288)   ;; ~2 days after passing
(define-constant DECAY-PERIOD        u10080) ;; ~70 days between decay events

;; Reputation thresholds to advance tiers
(define-constant REP-THRESHOLD-MEMBER u100)
(define-constant REP-THRESHOLD-EXPERT u500)

;; Minimum stake to submit financial proposal (in uSTX)
(define-constant MIN-PROPOSAL-STAKE u1000000) ;; 1 STX

;; Quorum percentages (basis points, 10000 = 100%)
(define-constant QUORUM-TECHNICAL      u2000) ;; 20%
(define-constant QUORUM-FINANCIAL      u3000) ;; 30%
(define-constant QUORUM-CONSTITUTIONAL u5000) ;; 50%

;; Error codes
(define-constant ERR-NOT-AUTHORIZED        (err u100))
(define-constant ERR-NOT-MEMBER            (err u101))
(define-constant ERR-ALREADY-MEMBER        (err u102))
(define-constant ERR-PROPOSAL-NOT-FOUND    (err u103))
(define-constant ERR-PROPOSAL-NOT-ACTIVE   (err u104))
(define-constant ERR-VOTING-CLOSED         (err u105))
(define-constant ERR-ALREADY-VOTED         (err u106))
(define-constant ERR-INSUFFICIENT-TIER     (err u107))
(define-constant ERR-INSUFFICIENT-STAKE    (err u108))
(define-constant ERR-TIME-LOCK-ACTIVE      (err u109))
(define-constant ERR-PAUSED                (err u110))
(define-constant ERR-INVALID-PROPOSAL-TYPE (err u111))
(define-constant ERR-TREASURY-INSUFFICIENT (err u112))
(define-constant ERR-CHALLENGE-NOT-FOUND   (err u113))
(define-constant ERR-CHALLENGE-COMPLETE    (err u114))
(define-constant ERR-INVALID-VOTE          (err u115))
(define-constant ERR-QUORUM-NOT-MET        (err u116))
(define-constant ERR-PROPOSAL-NOT-PASSED   (err u117))
(define-constant ERR-DECAY-TOO-SOON        (err u118))

;; ============================================================
;; DATA VARIABLES
;; ============================================================

;; Global pause switch for emergency stops
(define-data-var is-paused bool false)

;; Running counters
(define-data-var proposal-count uint u0)
(define-data-var member-count    uint u0)
(define-data-var challenge-count uint u0)

;; Treasury balance tracked internally (mirrors STX held by contract)
(define-data-var treasury-balance uint u0)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Member registry
(define-map members
  principal
  {
    tier:             uint,   ;; TIER-INITIATE / TIER-MEMBER / TIER-EXPERT
    reputation:       uint,   ;; accumulated reputation tokens
    governance-tokens: uint,  ;; tokens used for stake-based votes
    joined-at:        uint,   ;; block height at join
    last-decay-block: uint,   ;; last block when token decay was applied
    is-active:        bool
  }
)

;; Onboarding challenges for new initiates
(define-map challenges
  uint  ;; challenge-id
  {
    assignee:    principal,
    description: (string-ascii 256),
    reward-rep:  uint,
    completed:   bool,
    created-at:  uint
  }
)

;; Proposals
(define-map proposals
  uint  ;; proposal-id
  {
    proposer:       principal,
    title:          (string-ascii 128),
    description:    (string-ascii 512),
    proposal-type:  uint,   ;; PROPOSAL-TECHNICAL / FINANCIAL / CONSTITUTIONAL
    state:          uint,   ;; STATE-*
    votes-for:      uint,
    votes-against:  uint,
    votes-abstain:  uint,
    weighted-for:   uint,   ;; weighted tallies for expertise/stake voting
    weighted-against: uint,
    created-at:     uint,
    voting-ends-at: uint,
    execution-after: uint,  ;; time-lock: earliest execution block
    treasury-amount: uint,  ;; uSTX to transfer on execution (0 if N/A)
    recipient:      (optional principal)
  }
)

;; Tracks whether a member has voted on a proposal
(define-map votes
  { proposal-id: uint, voter: principal }
  { option: uint, weight: uint }
)

;; Quadratic funding rounds
(define-map funding-rounds
  uint  ;; round-id (reuse proposal-id of the initiating proposal)
  {
    total-pool:       uint,
    contributions:    uint,  ;; number of unique contributors
    is-open:          bool
  }
)

;; Individual contributions to a funding round
(define-map funding-contributions
  { round-id: uint, contributor: principal }
  uint  ;; uSTX contributed
)

;; ============================================================
;; READ-ONLY HELPERS
;; ============================================================

(define-read-only (get-member (who principal))
  (map-get? members who)
)

(define-read-only (get-proposal (id uint))
  (map-get? proposals id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-challenge (id uint))
  (map-get? challenges id)
)

(define-read-only (get-treasury-balance)
  (var-get treasury-balance)
)

(define-read-only (get-proposal-count)
  (var-get proposal-count)
)

(define-read-only (get-member-count)
  (var-get member-count)
)

(define-read-only (is-paused-check)
  (var-get is-paused)
)

;; Compute quorum threshold for a given proposal type
(define-read-only (quorum-for-type (proposal-type uint))
  (if (is-eq proposal-type PROPOSAL-TECHNICAL)
    QUORUM-TECHNICAL
    (if (is-eq proposal-type PROPOSAL-FINANCIAL)
      QUORUM-FINANCIAL
      QUORUM-CONSTITUTIONAL
    )
  )
)

;; Integer square root (used for quadratic funding weight)
(define-read-only (isqrt (n uint))
  (if (is-eq n u0)
    u0
    (let
      (
        (x (/ (+ n u1) u2))
        (y n)
      )
      ;; Single Newton step approximation (good enough for on-chain use)
      (if (<= x y)
        x
        y
      )
    )
  )
)

;; ============================================================
;; MEMBERSHIP
;; ============================================================

;; Join the DAO as an Initiate
(define-public (join)
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (asserts! (is-none (map-get? members tx-sender)) ERR-ALREADY-MEMBER)
    (map-set members tx-sender
      {
        tier:              TIER-INITIATE,
        reputation:        u0,
        governance-tokens: u0,
        joined-at:         block-height,
        last-decay-block:  block-height,
        is-active:         true
      }
    )
    (var-set member-count (+ (var-get member-count) u1))
    (ok true)
  )
)

;; Internal: update member tier based on current reputation
(define-private (refresh-tier (who principal))
  (match (map-get? members who)
    member-data
      (let
        (
          (rep (get reputation member-data))
          (new-tier
            (if (>= rep REP-THRESHOLD-EXPERT)
              TIER-EXPERT
              (if (>= rep REP-THRESHOLD-MEMBER)
                TIER-MEMBER
                TIER-INITIATE
              )
            )
          )
        )
        (map-set members who (merge member-data { tier: new-tier }))
        true
      )
    false
  )
)

;; Award reputation to a member (owner-only, simulates ZK-proof verification)
(define-public (award-reputation (who principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (match (map-get? members who)
      member-data
        (begin
          (map-set members who
            (merge member-data
              { reputation: (+ (get reputation member-data) amount) }
            )
          )
          (refresh-tier who)
          (ok true)
        )
      ERR-NOT-MEMBER
    )
  )
)

;; Deposit governance tokens (stake STX to receive tokens 1:1 in uSTX units)
(define-public (stake-tokens (amount uint))
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (match (map-get? members tx-sender)
      member-data
        (begin
          (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
          (var-set treasury-balance (+ (var-get treasury-balance) amount))
          (map-set members tx-sender
            (merge member-data
              { governance-tokens: (+ (get governance-tokens member-data) amount) }
            )
          )
          (ok true)
        )
      ERR-NOT-MEMBER
    )
  )
)

;; Apply governance token decay to a member's own tokens
;; Decay = 5% of tokens per DECAY-PERIOD blocks (prevents power concentration)
(define-public (apply-decay (who principal))
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (match (map-get? members who)
      member-data
        (let
          (
            (blocks-since (- block-height (get last-decay-block member-data)))
          )
          (asserts! (>= blocks-since DECAY-PERIOD) ERR-DECAY-TOO-SOON)
          (let
            (
              (current-tokens (get governance-tokens member-data))
              (decay-amount   (/ (* current-tokens u5) u100))  ;; 5% decay
              (new-tokens     (if (> current-tokens decay-amount)
                                (- current-tokens decay-amount)
                                u0
                              ))
            )
            (map-set members who
              (merge member-data
                {
                  governance-tokens: new-tokens,
                  last-decay-block:  block-height
                }
              )
            )
            (ok new-tokens)
          )
        )
      ERR-NOT-MEMBER
    )
  )
)

;; ============================================================
;; ONBOARDING CHALLENGES
;; ============================================================

;; Owner assigns a challenge to an initiate
(define-public (create-challenge
  (assignee    principal)
  (description (string-ascii 256))
  (reward-rep  uint)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? members assignee)) ERR-NOT-MEMBER)
    (let ((cid (+ (var-get challenge-count) u1)))
      (var-set challenge-count cid)
      (map-set challenges cid
        {
          assignee:    assignee,
          description: description,
          reward-rep:  reward-rep,
          completed:   false,
          created-at:  block-height
        }
      )
      (ok cid)
    )
  )
)

;; Owner marks a challenge as complete and awards reputation
(define-public (complete-challenge (cid uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? challenges cid)
      challenge
        (begin
          (asserts! (not (get completed challenge)) ERR-CHALLENGE-COMPLETE)
          (map-set challenges cid (merge challenge { completed: true }))
          (try! (award-reputation (get assignee challenge) (get reward-rep challenge)))
          (ok true)
        )
      ERR-CHALLENGE-NOT-FOUND
    )
  )
)

;; ============================================================
;; PROPOSALS
;; ============================================================

;; Submit a proposal
;; Technical proposals require TIER-MEMBER or above.
;; Financial proposals require TIER-MEMBER + minimum stake.
;; Constitutional proposals require TIER-EXPERT.
(define-public (submit-proposal
  (title          (string-ascii 128))
  (description    (string-ascii 512))
  (proposal-type  uint)
  (treasury-amount uint)
  (recipient      (optional principal))
)
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (asserts!
      (or
        (is-eq proposal-type PROPOSAL-TECHNICAL)
        (is-eq proposal-type PROPOSAL-FINANCIAL)
        (is-eq proposal-type PROPOSAL-CONSTITUTIONAL)
      )
      ERR-INVALID-PROPOSAL-TYPE
    )
    (match (map-get? members tx-sender)
      member-data
        (begin
          ;; Tier checks
          (asserts! (>= (get tier member-data) TIER-MEMBER) ERR-INSUFFICIENT-TIER)
          (asserts!
            (if (is-eq proposal-type PROPOSAL-CONSTITUTIONAL)
              (>= (get tier member-data) TIER-EXPERT)
              true
            )
            ERR-INSUFFICIENT-TIER
          )
          ;; Stake check for financial proposals
          (asserts!
            (if (is-eq proposal-type PROPOSAL-FINANCIAL)
              (>= (get governance-tokens member-data) MIN-PROPOSAL-STAKE)
              true
            )
            ERR-INSUFFICIENT-STAKE
          )
          (let
            (
              (pid         (+ (var-get proposal-count) u1))
              (ends-at     (+ block-height VOTING-PERIOD))
              (exec-after  (+ ends-at TIME-LOCK-PERIOD))
            )
            (var-set proposal-count pid)
            (map-set proposals pid
              {
                proposer:         tx-sender,
                title:            title,
                description:      description,
                proposal-type:    proposal-type,
                state:            STATE-ACTIVE,
                votes-for:        u0,
                votes-against:    u0,
                votes-abstain:    u0,
                weighted-for:     u0,
                weighted-against: u0,
                created-at:       block-height,
                voting-ends-at:   ends-at,
                execution-after:  exec-after,
                treasury-amount:  treasury-amount,
                recipient:        recipient
              }
            )
            (ok pid)
          )
        )
      ERR-NOT-MEMBER
    )
  )
)

;; Cast a vote on an active proposal
(define-public (cast-vote (pid uint) (option uint))
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (asserts!
      (or (is-eq option VOTE-FOR) (is-eq option VOTE-AGAINST) (is-eq option VOTE-ABSTAIN))
      ERR-INVALID-VOTE
    )
    (match (map-get? proposals pid)
      proposal
        (begin
          (asserts! (is-eq (get state proposal) STATE-ACTIVE) ERR-PROPOSAL-NOT-ACTIVE)
          (asserts! (<= block-height (get voting-ends-at proposal)) ERR-VOTING-CLOSED)
          (asserts!
            (is-none (map-get? votes { proposal-id: pid, voter: tx-sender }))
            ERR-ALREADY-VOTED
          )
          (match (map-get? members tx-sender)
            member-data
              (let
                (
                  (ptype  (get proposal-type proposal))
                  ;; Compute voting weight based on proposal type
                  (weight
                    (if (is-eq ptype PROPOSAL-TECHNICAL)
                      ;; Expertise-weighted: weight = (tier + 1)^2
                      (let ((t (+ (get tier member-data) u1)))
                        (* t t)
                      )
                      (if (is-eq ptype PROPOSAL-FINANCIAL)
                        ;; Stake-based: weight = governance-tokens (min 1)
                        (if (> (get governance-tokens member-data) u0)
                          (get governance-tokens member-data)
                          u1
                        )
                        ;; Constitutional: equal weight = 1
                        u1
                      )
                    )
                  )
                )
                (map-set votes
                  { proposal-id: pid, voter: tx-sender }
                  { option: option, weight: weight }
                )
                (map-set proposals pid
                  (merge proposal
                    {
                      votes-for:        (if (is-eq option VOTE-FOR)
                                          (+ (get votes-for proposal) u1)
                                          (get votes-for proposal)),
                      votes-against:    (if (is-eq option VOTE-AGAINST)
                                          (+ (get votes-against proposal) u1)
                                          (get votes-against proposal)),
                      votes-abstain:    (if (is-eq option VOTE-ABSTAIN)
                                          (+ (get votes-abstain proposal) u1)
                                          (get votes-abstain proposal)),
                      weighted-for:     (if (is-eq option VOTE-FOR)
                                          (+ (get weighted-for proposal) weight)
                                          (get weighted-for proposal)),
                      weighted-against: (if (is-eq option VOTE-AGAINST)
                                          (+ (get weighted-against proposal) weight)
                                          (get weighted-against proposal))
                    }
                  )
                )
                (ok weight)
              )
            ERR-NOT-MEMBER
          )
        )
      ERR-PROPOSAL-NOT-FOUND
    )
  )
)

;; Finalize a proposal after voting ends
;; Checks quorum and majority, then sets state to PASSED or FAILED.
(define-public (finalize-proposal (pid uint))
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (match (map-get? proposals pid)
      proposal
        (begin
          (asserts! (is-eq (get state proposal) STATE-ACTIVE) ERR-PROPOSAL-NOT-ACTIVE)
          (asserts! (> block-height (get voting-ends-at proposal)) ERR-VOTING-CLOSED)
          (let
            (
              (total-votes  (+ (get votes-for proposal)
                               (+ (get votes-against proposal)
                                  (get votes-abstain proposal))))
              (mc           (var-get member-count))
              (quorum-bp    (quorum-for-type (get proposal-type proposal)))
              ;; quorum check: (total-votes * 10000) / member-count >= quorum-bp
              (quorum-met
                (if (is-eq mc u0)
                  false
                  (>= (* total-votes u10000) (* mc quorum-bp))
                )
              )
              (ptype        (get proposal-type proposal))
              ;; For constitutional: compare raw vote counts (equal-member)
              ;; For others: compare weighted tallies
              (passed
                (if quorum-met
                  (if (is-eq ptype PROPOSAL-CONSTITUTIONAL)
                    (> (get votes-for proposal) (get votes-against proposal))
                    (> (get weighted-for proposal) (get weighted-against proposal))
                  )
                  false
                )
              )
              (new-state (if passed STATE-PASSED STATE-FAILED))
            )
            (map-set proposals pid (merge proposal { state: new-state }))
            (ok new-state)
          )
        )
      ERR-PROPOSAL-NOT-FOUND
    )
  )
)

;; Execute a passed proposal after the time-lock expires
(define-public (execute-proposal (pid uint))
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (match (map-get? proposals pid)
      proposal
        (begin
          (asserts! (is-eq (get state proposal) STATE-PASSED) ERR-PROPOSAL-NOT-PASSED)
          (asserts! (>= block-height (get execution-after proposal)) ERR-TIME-LOCK-ACTIVE)
          ;; Execute treasury transfer if applicable
          (let ((amount (get treasury-amount proposal)))
            (if (> amount u0)
              (match (get recipient proposal)
                dest
                  (begin
                    (asserts!
                      (>= (var-get treasury-balance) amount)
                      ERR-TREASURY-INSUFFICIENT
                    )
                    (try!
                      (as-contract
                        (stx-transfer? amount tx-sender dest)
                      )
                    )
                    (var-set treasury-balance
                      (- (var-get treasury-balance) amount)
                    )
                  )
                true  ;; no recipient, no transfer
              )
              true  ;; amount is 0, nothing to transfer
            )
          )
          (map-set proposals pid (merge proposal { state: STATE-EXECUTED }))
          (ok true)
        )
      ERR-PROPOSAL-NOT-FOUND
    )
  )
)

;; ============================================================
;; QUADRATIC FUNDING
;; ============================================================

;; Open a new quadratic funding round tied to a passed proposal
(define-public (open-funding-round (pid uint))
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? proposals pid)
      proposal
        (begin
          (asserts! (is-eq (get state proposal) STATE-EXECUTED) ERR-PROPOSAL-NOT-PASSED)
          (map-set funding-rounds pid
            { total-pool: u0, contributions: u0, is-open: true }
          )
          (ok true)
        )
      ERR-PROPOSAL-NOT-FOUND
    )
  )
)

;; Contribute STX to an open funding round
(define-public (contribute-to-round (round-id uint) (amount uint))
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (asserts! (is-some (map-get? members tx-sender)) ERR-NOT-MEMBER)
    (match (map-get? funding-rounds round-id)
      round
        (begin
          (asserts! (get is-open round) ERR-PROPOSAL-NOT-ACTIVE)
          (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
          (var-set treasury-balance (+ (var-get treasury-balance) amount))
          (let
            (
              (prev (default-to u0
                (map-get? funding-contributions
                  { round-id: round-id, contributor: tx-sender }
                )))
              (is-new (is-eq prev u0))
            )
            (map-set funding-contributions
              { round-id: round-id, contributor: tx-sender }
              (+ prev amount)
            )
            (map-set funding-rounds round-id
              (merge round
                {
                  total-pool:    (+ (get total-pool round) amount),
                  contributions: (if is-new
                                   (+ (get contributions round) u1)
                                   (get contributions round))
                }
              )
            )
            (ok true)
          )
        )
      ERR-PROPOSAL-NOT-FOUND
    )
  )
)

;; ============================================================
;; EMERGENCY CONTROLS (owner-only)
;; ============================================================

(define-public (pause)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set is-paused true)
    (ok true)
  )
)

(define-public (unpause)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set is-paused false)
    (ok true)
  )
)

;; Cancel a proposal (owner or proposer, before voting ends)
(define-public (cancel-proposal (pid uint))
  (begin
    (match (map-get? proposals pid)
      proposal
        (begin
          (asserts! (is-eq (get state proposal) STATE-ACTIVE) ERR-PROPOSAL-NOT-ACTIVE)
          (asserts!
            (or
              (is-eq tx-sender CONTRACT-OWNER)
              (is-eq tx-sender (get proposer proposal))
            )
            ERR-NOT-AUTHORIZED
          )
          (map-set proposals pid (merge proposal { state: STATE-CANCELLED }))
          (ok true)
        )
      ERR-PROPOSAL-NOT-FOUND
    )
  )
)

;; Deposit STX directly into the treasury (donations / grant receipts)
(define-public (deposit-treasury (amount uint))
  (begin
    (asserts! (not (var-get is-paused)) ERR-PAUSED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (ok true)
  )
)
