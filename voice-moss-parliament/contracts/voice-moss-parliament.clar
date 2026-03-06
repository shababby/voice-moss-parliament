;; VoiceMoss Parliament - Dispute Resolution DAO

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED        (err u100))
(define-constant ERR-DISPUTE-NOT-FOUND     (err u101))
(define-constant ERR-INVALID-LAYER         (err u102))
(define-constant ERR-ALREADY-VOTED         (err u103))
(define-constant ERR-DISPUTE-CLOSED        (err u104))
(define-constant ERR-INSUFFICIENT-STAKE    (err u105))
(define-constant ERR-APPEAL-WINDOW-CLOSED  (err u106))
(define-constant ERR-NOT-MEDIATOR          (err u107))
(define-constant ERR-INVALID-STATUS        (err u108))

;; Layer identifiers
(define-constant LAYER-SPORE    u1)
(define-constant LAYER-RHIZOID  u2)
(define-constant LAYER-CANOPY   u3)

;; Dispute statuses
(define-constant STATUS-OPEN       u1)
(define-constant STATUS-MEDIATION  u2)
(define-constant STATUS-ARBITRATION u3)
(define-constant STATUS-RESOLVED   u4)
(define-constant STATUS-APPEALED   u5)

;; Stake and timing parameters
(define-constant BASE-STAKE-AMOUNT      u1000000)   ;; 1 STX in micro-STX
(define-constant COMPLEXITY-MULTIPLIER  u500000)    ;; 0.5 STX per complexity unit
(define-constant APPEAL-WINDOW-BLOCKS   u144)       ;; ~24 hours at 10 min/block
(define-constant VOTE-WEIGHT-PRECISION  u1000)

;; ============================================================
;; DATA VARS
;; ============================================================

(define-data-var dispute-nonce uint u0)
(define-data-var total-resolutions uint u0)
(define-data-var protocol-fee-rate uint u50)  ;; 5.0% in basis points / 10

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Core dispute record
(define-map disputes
  { dispute-id: uint }
  {
    claimant:        principal,
    respondent:      principal,
    description:     (string-utf8 500),
    domain:          (string-ascii 64),
    complexity:      uint,           ;; 1-10 scale
    layer:           uint,
    status:          uint,
    stake-amount:    uint,
    created-at:      uint,
    resolved-at:     uint,
    resolution-hash: (buff 32),      ;; keccak256 of resolution text
    resolution-for:  (optional principal),
    appeal-deadline: uint
  }
)

;; Voice gradient votes per dispute
(define-map dispute-votes
  { dispute-id: uint, voter: principal }
  {
    weight:      uint,
    in-favor:    bool,   ;; true = for claimant, false = for respondent
    voted-at:    uint
  }
)

;; Aggregate vote tallies
(define-map vote-tallies
  { dispute-id: uint }
  {
    claimant-weight:   uint,
    respondent-weight: uint,
    total-voters:      uint
  }
)

;; Mediator registry (Rhizoid Layer experts)
(define-map mediators
  { mediator: principal }
  {
    domain:          (string-ascii 64),
    reputation:      uint,    ;; 0-1000 scale (Reputation Pollination score)
    cases-handled:   uint,
    successful-cases: uint,
    staked:          uint,
    active:          bool
  }
)

;; Mediator assignments per dispute
(define-map dispute-mediator
  { dispute-id: uint }
  { mediator: principal }
)

;; Member reputation (Voice Gradient score)
(define-map member-reputation
  { member: principal }
  {
    accuracy-score:  uint,   ;; 0-1000
    stake-duration:  uint,   ;; blocks staked
    domain-scores:   uint,   ;; simplified single domain score
    total-votes:     uint,
    correct-votes:   uint
  }
)

;; Stakes locked per dispute per participant
(define-map dispute-stakes
  { dispute-id: uint, participant: principal }
  { amount: uint, locked-at: uint }
)

;; Appeals
(define-map appeals
  { dispute-id: uint }
  {
    appellant:    principal,
    reason:       (string-utf8 300),
    appealed-at:  uint,
    resolved:     bool
  }
)

;; ============================================================
;; READ-ONLY HELPERS
;; ============================================================

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

(define-read-only (get-vote-tally (dispute-id uint))
  (map-get? vote-tallies { dispute-id: dispute-id })
)

(define-read-only (get-mediator (address principal))
  (map-get? mediators { mediator: address })
)

(define-read-only (get-member-reputation (member principal))
  (map-get? member-reputation { member: member })
)

(define-read-only (get-appeal (dispute-id uint))
  (map-get? appeals { dispute-id: dispute-id })
)

(define-read-only (get-dispute-stake (dispute-id uint) (participant principal))
  (map-get? dispute-stakes { dispute-id: dispute-id, participant: participant })
)

;; Compute the required stake for a given complexity (1-10)
(define-read-only (compute-required-stake (complexity uint))
  (+ BASE-STAKE-AMOUNT (* COMPLEXITY-MULTIPLIER complexity))
)

;; Compute voice weight for a voter (simplified Voice Gradient Protocol)
(define-read-only (compute-voice-weight (voter principal))
  (match (map-get? member-reputation { member: voter })
    rep
      (let (
        (accuracy  (get accuracy-score rep))
        (duration  (if (> (get stake-duration rep) u1000) u1000 (get stake-duration rep)))
        (domain-w  (get domain-scores rep))
      )
        ;; Weighted blend: 50% accuracy, 30% duration, 20% domain
        (/ (+ (* accuracy u500) (* duration u300) (* domain-w u200)) VOTE-WEIGHT-PRECISION)
      )
    VOTE-WEIGHT-PRECISION  ;; default weight of 1000 for new members
  )
)

;; ============================================================
;; MEDIATOR MANAGEMENT
;; ============================================================

;; Register as a mediator (Rhizoid Layer expert)
(define-public (register-mediator
    (domain (string-ascii 64))
    (initial-stake uint))
  (begin
    (asserts! (>= initial-stake BASE-STAKE-AMOUNT) ERR-INSUFFICIENT-STAKE)
    (try! (stx-transfer? initial-stake tx-sender (as-contract tx-sender)))
    (map-set mediators
      { mediator: tx-sender }
      {
        domain:           domain,
        reputation:       u500,
        cases-handled:    u0,
        successful-cases: u0,
        staked:           initial-stake,
        active:           true
      }
    )
    (ok true)
  )
)

;; Deactivate mediator self
(define-public (deactivate-mediator)
  (match (map-get? mediators { mediator: tx-sender })
    med
      (begin
        (map-set mediators
          { mediator: tx-sender }
          (merge med { active: false })
        )
        (ok true)
      )
    ERR-NOT-MEDIATOR
  )
)

;; ============================================================
;; DISPUTE LIFECYCLE
;; ============================================================

;; File a new dispute (Spore Layer entry)
(define-public (file-dispute
    (respondent principal)
    (description (string-utf8 500))
    (domain (string-ascii 64))
    (complexity uint))
  (let (
    (id             (+ (var-get dispute-nonce) u1))
    (required-stake (compute-required-stake complexity))
  )
    (asserts! (and (>= complexity u1) (<= complexity u10)) ERR-INVALID-LAYER)
    (asserts! (not (is-eq tx-sender respondent)) ERR-NOT-AUTHORIZED)
    (try! (stx-transfer? required-stake tx-sender (as-contract tx-sender)))
    (map-set disputes
      { dispute-id: id }
      {
        claimant:        tx-sender,
        respondent:      respondent,
        description:     description,
        domain:          domain,
        complexity:      complexity,
        layer:           LAYER-SPORE,
        status:          STATUS-OPEN,
        stake-amount:    required-stake,
        created-at:      block-height,
        resolved-at:     u0,
        resolution-hash: 0x0000000000000000000000000000000000000000000000000000000000000000,
        resolution-for:  none,
        appeal-deadline: u0
      }
    )
    (map-set dispute-stakes
      { dispute-id: id, participant: tx-sender }
      { amount: required-stake, locked-at: block-height }
    )
    (map-set vote-tallies
      { dispute-id: id }
      { claimant-weight: u0, respondent-weight: u0, total-voters: u0 }
    )
    (var-set dispute-nonce id)
    (ok id)
  )
)

;; Respondent stakes to participate
(define-public (respond-to-dispute (dispute-id uint))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute
      (let ((required-stake (compute-required-stake (get complexity dispute))))
        (asserts! (is-eq tx-sender (get respondent dispute)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status dispute) STATUS-OPEN) ERR-DISPUTE-CLOSED)
        (try! (stx-transfer? required-stake tx-sender (as-contract tx-sender)))
        (map-set dispute-stakes
          { dispute-id: dispute-id, participant: tx-sender }
          { amount: required-stake, locked-at: block-height }
        )
        (ok true)
      )
    ERR-DISPUTE-NOT-FOUND
  )
)

;; Escalate dispute to Rhizoid Layer mediation (owner or auto trigger)
(define-public (escalate-to-mediation
    (dispute-id uint)
    (mediator principal))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute
      (begin
        (asserts!
          (or (is-eq tx-sender CONTRACT-OWNER)
              (is-eq tx-sender (get claimant dispute))
              (is-eq tx-sender (get respondent dispute)))
          ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status dispute) STATUS-OPEN) ERR-INVALID-STATUS)
        (asserts!
          (match (map-get? mediators { mediator: mediator })
            med (get active med)
            false)
          ERR-NOT-MEDIATOR)
        (map-set disputes
          { dispute-id: dispute-id }
          (merge dispute { layer: LAYER-RHIZOID, status: STATUS-MEDIATION })
        )
        (map-set dispute-mediator
          { dispute-id: dispute-id }
          { mediator: mediator }
        )
        (ok true)
      )
    ERR-DISPUTE-NOT-FOUND
  )
)

;; Escalate to Canopy Layer governance arbitration
(define-public (escalate-to-arbitration (dispute-id uint))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute
      (begin
        (asserts!
          (or (is-eq tx-sender CONTRACT-OWNER)
              (is-eq tx-sender (get claimant dispute))
              (is-eq tx-sender (get respondent dispute)))
          ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status dispute) STATUS-MEDIATION) ERR-INVALID-STATUS)
        (map-set disputes
          { dispute-id: dispute-id }
          (merge dispute { layer: LAYER-CANOPY, status: STATUS-ARBITRATION })
        )
        (ok true)
      )
    ERR-DISPUTE-NOT-FOUND
  )
)

;; ============================================================
;; VOICE GRADIENT VOTING
;; ============================================================

;; Cast a weighted vote on an open or mediation-stage dispute
(define-public (cast-vote
    (dispute-id uint)
    (in-favor-of-claimant bool))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute
      (let ((weight (compute-voice-weight tx-sender)))
        (asserts!
          (or (is-eq (get status dispute) STATUS-OPEN)
              (is-eq (get status dispute) STATUS-MEDIATION)
              (is-eq (get status dispute) STATUS-ARBITRATION))
          ERR-DISPUTE-CLOSED)
        (asserts!
          (is-none (map-get? dispute-votes { dispute-id: dispute-id, voter: tx-sender }))
          ERR-ALREADY-VOTED)
        (asserts!
          (and (not (is-eq tx-sender (get claimant dispute)))
               (not (is-eq tx-sender (get respondent dispute))))
          ERR-NOT-AUTHORIZED)
        (map-set dispute-votes
          { dispute-id: dispute-id, voter: tx-sender }
          { weight: weight, in-favor: in-favor-of-claimant, voted-at: block-height }
        )
        ;; Update tallies
        (match (map-get? vote-tallies { dispute-id: dispute-id })
          tally
            (map-set vote-tallies
              { dispute-id: dispute-id }
              (if in-favor-of-claimant
                (merge tally {
                  claimant-weight: (+ (get claimant-weight tally) weight),
                  total-voters:    (+ (get total-voters tally) u1)
                })
                (merge tally {
                  respondent-weight: (+ (get respondent-weight tally) weight),
                  total-voters:      (+ (get total-voters tally) u1)
                })
              )
            )
          true  ;; tally always set on file-dispute; safe to ignore
        )
        (ok weight)
      )
    ERR-DISPUTE-NOT-FOUND
  )
)

;; ============================================================
;; RESOLUTION
;; ============================================================

;; Resolve a dispute (mediator or contract owner)
(define-public (resolve-dispute
    (dispute-id uint)
    (resolution-for principal)
    (resolution-hash (buff 32)))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute
      (let (
        (is-mediator
          (match (map-get? dispute-mediator { dispute-id: dispute-id })
            dm (is-eq tx-sender (get mediator dm))
            false))
      )
        (asserts!
          (or (is-eq tx-sender CONTRACT-OWNER) is-mediator)
          ERR-NOT-AUTHORIZED)
        (asserts!
          (or (is-eq (get status dispute) STATUS-OPEN)
              (is-eq (get status dispute) STATUS-MEDIATION)
              (is-eq (get status dispute) STATUS-ARBITRATION))
          ERR-DISPUTE-CLOSED)
        (asserts!
          (or (is-eq resolution-for (get claimant dispute))
              (is-eq resolution-for (get respondent dispute)))
          ERR-NOT-AUTHORIZED)
        ;; Update dispute record
        (map-set disputes
          { dispute-id: dispute-id }
          (merge dispute {
            status:          STATUS-RESOLVED,
            resolved-at:     block-height,
            resolution-hash: resolution-hash,
            resolution-for:  (some resolution-for),
            appeal-deadline: (+ block-height APPEAL-WINDOW-BLOCKS)
          })
        )
        ;; Update mediator stats if applicable
        (match (map-get? dispute-mediator { dispute-id: dispute-id })
          dm
            (match (map-get? mediators { mediator: (get mediator dm) })
              med
                (map-set mediators
                  { mediator: (get mediator dm) }
                  (merge med {
                    cases-handled:    (+ (get cases-handled med) u1),
                    successful-cases: (+ (get successful-cases med) u1),
                    reputation:
                      (if (>= (get reputation med) u990)
                        u1000
                        (+ (get reputation med) u10))
                  })
                )
              true
            )
          true
        )
        (var-set total-resolutions (+ (var-get total-resolutions) u1))
        (ok true)
      )
    ERR-DISPUTE-NOT-FOUND
  )
)

;; Disburse stakes after resolution (no active appeal)
(define-public (disburse-stakes (dispute-id uint))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute
      (begin
        (asserts! (is-eq (get status dispute) STATUS-RESOLVED) ERR-INVALID-STATUS)
        (asserts! (> block-height (get appeal-deadline dispute)) ERR-APPEAL-WINDOW-CLOSED)
        (match (get resolution-for dispute)
          winner
            (let (
              (claimant-stake
                (match (map-get? dispute-stakes
                    { dispute-id: dispute-id, participant: (get claimant dispute) })
                  s (get amount s)
                  u0))
              (respondent-stake
                (match (map-get? dispute-stakes
                    { dispute-id: dispute-id, participant: (get respondent dispute) })
                  s (get amount s)
                  u0))
              (total-pot  (+ claimant-stake respondent-stake))
              (fee        (/ (* total-pot (var-get protocol-fee-rate)) u1000))
              (payout     (- total-pot fee))
            )
              (try! (as-contract (stx-transfer? payout tx-sender winner)))
              (ok payout)
            )
          ERR-INVALID-STATUS
        )
      )
    ERR-DISPUTE-NOT-FOUND
  )
)

;; ============================================================
;; APPEALS PROCESS
;; ============================================================

(define-public (file-appeal
    (dispute-id uint)
    (reason (string-utf8 300)))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute
      (begin
        (asserts! (is-eq (get status dispute) STATUS-RESOLVED) ERR-INVALID-STATUS)
        (asserts! (<= block-height (get appeal-deadline dispute)) ERR-APPEAL-WINDOW-CLOSED)
        (asserts!
          (or (is-eq tx-sender (get claimant dispute))
              (is-eq tx-sender (get respondent dispute)))
          ERR-NOT-AUTHORIZED)
        (map-set disputes
          { dispute-id: dispute-id }
          (merge dispute { status: STATUS-APPEALED })
        )
        (map-set appeals
          { dispute-id: dispute-id }
          {
            appellant:   tx-sender,
            reason:      reason,
            appealed-at: block-height,
            resolved:    false
          }
        )
        (ok true)
      )
    ERR-DISPUTE-NOT-FOUND
  )
)

;; Resolve an appeal (contract owner / Canopy governance)
(define-public (resolve-appeal
    (dispute-id uint)
    (uphold-original bool)
    (new-winner (optional principal)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? disputes { dispute-id: dispute-id })
      dispute
        (begin
          (asserts! (is-eq (get status dispute) STATUS-APPEALED) ERR-INVALID-STATUS)
          (match (map-get? appeals { dispute-id: dispute-id })
            appeal
              (begin
                (map-set appeals
                  { dispute-id: dispute-id }
                  (merge appeal { resolved: true })
                )
                (if uphold-original
                  (map-set disputes
                    { dispute-id: dispute-id }
                    (merge dispute {
                      status:          STATUS-RESOLVED,
                      appeal-deadline: (+ block-height APPEAL-WINDOW-BLOCKS)
                    })
                  )
                  (map-set disputes
                    { dispute-id: dispute-id }
                    (merge dispute {
                      status:          STATUS-RESOLVED,
                      resolution-for:  new-winner,
                      appeal-deadline: (+ block-height APPEAL-WINDOW-BLOCKS)
                    })
                  )
                )
                (ok true)
              )
            ERR-DISPUTE-NOT-FOUND
          )
        )
      ERR-DISPUTE-NOT-FOUND
    )
  )
)

;; ============================================================
;; REPUTATION POLLINATION
;; ============================================================

;; Update member reputation after dispute resolution
;; Called post-resolution to reward accurate voters
(define-public (update-voter-reputation
    (dispute-id uint)
    (voter principal))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute
      (begin
        (asserts! (is-eq (get status dispute) STATUS-RESOLVED) ERR-INVALID-STATUS)
        (match (map-get? dispute-votes { dispute-id: dispute-id, voter: voter })
          vote
            (let (
              (winner    (get resolution-for dispute))
              (voted-for (get in-favor vote))
            )
              (match winner
                w
                  (let (
                    (correct
                      (or
                        (and voted-for (is-eq w (get claimant dispute)))
                        (and (not voted-for) (is-eq w (get respondent dispute)))))
                    (current-rep
                      (default-to
                        { accuracy-score: u500, stake-duration: u0,
                          domain-scores: u500, total-votes: u0, correct-votes: u0 }
                        (map-get? member-reputation { member: voter })))
                  )
                    (map-set member-reputation
                      { member: voter }
                      (merge current-rep {
                        total-votes:   (+ (get total-votes current-rep) u1),
                        correct-votes:
                          (if correct
                            (+ (get correct-votes current-rep) u1)
                            (get correct-votes current-rep)),
                        accuracy-score:
                          (if correct
                            (if (>= (get accuracy-score current-rep) u990) u1000
                              (+ (get accuracy-score current-rep) u10))
                            (if (<= (get accuracy-score current-rep) u10) u0
                              (- (get accuracy-score current-rep) u10)))
                      })
                    )
                    (ok true)
                  )
                ERR-INVALID-STATUS
              )
            )
          ERR-DISPUTE-NOT-FOUND
        )
      )
    ERR-DISPUTE-NOT-FOUND
  )
)

;; ============================================================
;; ADMIN
;; ============================================================

(define-public (set-protocol-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-rate u200) ERR-NOT-AUTHORIZED)  ;; max 20%
    (var-set protocol-fee-rate new-rate)
    (ok true)
  )
)

(define-read-only (get-protocol-stats)
  {
    total-disputes:    (var-get dispute-nonce),
    total-resolutions: (var-get total-resolutions),
    fee-rate:          (var-get protocol-fee-rate)
  }
)
