;; DECENTRALIZED COMMUNITY GOVERNANCE SMART CONTRACT
;; A comprehensive voting platform for decentralized community decision-making
;; Features weighted voting, stake-based proposal creation, and transparent governance

;; CONTRACT ADMINISTRATION
(define-constant GOVERNANCE-CONTRACT-ADMINISTRATOR tx-sender)

;; ERROR CONSTANTS AND DEFINITIONS
;; Authentication and Authorization Errors
(define-constant ERR-UNAUTHORIZED-ACCESS-DENIED (err u100))
(define-constant ERR-FORBIDDEN-ACTION-ATTEMPTED (err u102))

;; Proposal Management Errors
(define-constant ERR-PROPOSAL-NOT-FOUND-IN-SYSTEM (err u101))
(define-constant ERR-PROPOSAL-ALREADY-EXISTS-ERROR (err u106))
(define-constant ERR-PROPOSAL-CREATION-FAILED-ERROR (err u110))

;; Voting Process Errors
(define-constant ERR-VOTING-PERIOD-HAS-EXPIRED (err u103))
(define-constant ERR-DUPLICATE-VOTE-SUBMISSION-ATTEMPT (err u104))
(define-constant ERR-INVALID-VOTE-CHOICE-PROVIDED (err u105))
(define-constant ERR-ACTIVE-VOTING-STILL-IN-PROGRESS (err u107))

;; Stake and Balance Errors
(define-constant ERR-INSUFFICIENT-STAKE-BALANCE-ERROR (err u108))

;; Parameter Validation Errors
(define-constant ERR-INVALID-PARAMETER-VALUE-PROVIDED (err u109))

;; VALIDATION CONSTANTS
(define-constant MAXIMUM-PROPOSAL-TITLE-LENGTH u100)
(define-constant MAXIMUM-PROPOSAL-DESCRIPTION-LENGTH u500)
(define-constant MINIMUM-VOTING-PERIOD-BLOCKS u144) ;; ~1 day minimum
(define-constant MAXIMUM-VOTING-PERIOD-BLOCKS u4032) ;; ~4 weeks maximum
(define-constant DEFAULT-MEMBER-VOTING-POWER u1)
(define-constant ADMINISTRATOR-VOTING-POWER-MULTIPLIER u10)
(define-constant MAXIMUM-INDIVIDUAL-VOTING-POWER u1000)

;; SYSTEM STATE VARIABLES
(define-data-var next-proposal-unique-identifier uint u1)
(define-data-var minimum-proposal-submission-stake uint u1000000) ;; 1 STX
(define-data-var standard-voting-period-duration uint u1008) ;; ~1 week in blocks
(define-data-var governance-system-currently-active bool true)

;; CORE DATA STRUCTURES AND MAPPINGS
;; Primary proposal storage with comprehensive metadata
(define-map community-governance-proposals
  { proposal-unique-identifier: uint }
  {
    proposal-display-title: (string-ascii 100),
    proposal-detailed-description: (string-ascii 500),
    proposal-creator-address: principal,
    voting-period-start-block-height: uint,
    voting-period-end-block-height: uint,
    total-affirmative-votes-count: uint,
    total-negative-votes-count: uint,
    unique-participants-count: uint,
    proposal-currently-active-status: bool,
    creator-submitted-stake-amount: uint,
    proposal-creation-block-height: uint
  }
)

;; Individual voting records with detailed metadata
(define-map community-member-vote-records
  { proposal-unique-identifier: uint, voting-participant-address: principal }
  {
    submitted-vote-choice: bool, ;; true = affirmative, false = negative
    participant-calculated-voting-weight: uint,
    vote-submission-block-height: uint,
    vote-submission-timestamp: uint
  }
)

;; Participant stake tracking for each proposal
(define-map proposal-participant-stake-tracking
  { proposal-unique-identifier: uint, participant-wallet-address: principal }
  uint
)

;; Community member voting power assignments
(define-map community-member-voting-power-registry
  { member-wallet-address: principal }
  {
    assigned-individual-voting-weight: uint,
    voting-power-assignment-block: uint,
    member-verification-status: bool
  }
)

;; Final proposal resolution and outcome tracking
(define-map proposal-final-resolution-records
  { proposal-unique-identifier: uint }
  {
    proposal-fully-resolved-status: bool,
    final-resolution-block-height: uint,
    determined-winning-outcome: (string-ascii 10),
    total-community-participation: uint
  }
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-proposal-comprehensive-details (proposal-identifier uint))
  (map-get? community-governance-proposals { proposal-unique-identifier: proposal-identifier })
)

(define-read-only (get-participant-voting-record (proposal-identifier uint) (participant-address principal))
  (map-get? community-member-vote-records { proposal-unique-identifier: proposal-identifier, voting-participant-address: participant-address })
)

(define-read-only (get-participant-staked-amount (proposal-identifier uint) (participant-address principal))
  (default-to u0 (map-get? proposal-participant-stake-tracking { proposal-unique-identifier: proposal-identifier, participant-wallet-address: participant-address }))
)

(define-read-only (get-member-current-voting-power (member-address principal))
  (match (map-get? community-member-voting-power-registry { member-wallet-address: member-address })
    member-voting-data (get assigned-individual-voting-weight member-voting-data)
    DEFAULT-MEMBER-VOTING-POWER
  )
)

(define-read-only (get-member-verification-status-check (member-address principal))
  (match (map-get? community-member-voting-power-registry { member-wallet-address: member-address })
    member-voting-data (get member-verification-status member-voting-data)
    false
  )
)

(define-read-only (get-current-proposal-counter-value)
  (var-get next-proposal-unique-identifier)
)

(define-read-only (get-minimum-stake-requirement-amount)
  (var-get minimum-proposal-submission-stake)
)

(define-read-only (get-standard-voting-period-duration)
  (var-get standard-voting-period-duration)
)

(define-read-only (get-governance-system-operational-status)
  (var-get governance-system-currently-active)
)

(define-read-only (check-if-voting-period-currently-active (proposal-identifier uint))
  (match (get-proposal-comprehensive-details proposal-identifier)
    proposal-detailed-information 
      (and 
        (get proposal-currently-active-status proposal-detailed-information)
        (<= stacks-block-height (get voting-period-end-block-height proposal-detailed-information))
        (>= stacks-block-height (get voting-period-start-block-height proposal-detailed-information))
        (var-get governance-system-currently-active)
      )
    false
  )
)

(define-read-only (calculate-comprehensive-proposal-outcome (proposal-identifier uint))
  (match (get-proposal-comprehensive-details proposal-identifier)
    proposal-detailed-information
      (let 
        (
          (total-affirmative-votes (get total-affirmative-votes-count proposal-detailed-information))
          (total-negative-votes (get total-negative-votes-count proposal-detailed-information))
          (combined-total-votes (+ total-affirmative-votes total-negative-votes))
        )
        (ok {
          proposal-unique-identifier: proposal-identifier,
          proposal-display-title: (get proposal-display-title proposal-detailed-information),
          counted-affirmative-votes: total-affirmative-votes,
          counted-negative-votes: total-negative-votes,
          unique-participants-total: (get unique-participants-count proposal-detailed-information),
          voting-period-currently-active: (check-if-voting-period-currently-active proposal-identifier),
          determined-outcome-result: (if (> total-affirmative-votes total-negative-votes) "approved" "rejected"),
          calculated-participation-rate: (if (> combined-total-votes u0) (/ (* total-affirmative-votes u100) combined-total-votes) u0)
        })
      )
    ERR-PROPOSAL-NOT-FOUND-IN-SYSTEM
  )
)

;; UTILITY AND HELPER FUNCTIONS
(define-private (increment-proposal-counter-and-get-next)
  (let ((current-proposal-counter (var-get next-proposal-unique-identifier)))
    (var-set next-proposal-unique-identifier (+ current-proposal-counter u1))
    current-proposal-counter
  )
)

(define-private (validate-proposal-submission-parameters (proposal-title (string-ascii 100)) (proposal-description (string-ascii 500)))
  (and
    (> (len proposal-title) u0)
    (> (len proposal-description) u0)
    (<= (len proposal-title) MAXIMUM-PROPOSAL-TITLE-LENGTH)
    (<= (len proposal-description) MAXIMUM-PROPOSAL-DESCRIPTION-LENGTH)
  )
)

(define-private (calculate-voting-period-end-block (voting-start-block uint))
  (+ voting-start-block (var-get standard-voting-period-duration))
)

;; ADMINISTRATIVE MANAGEMENT FUNCTIONS
(define-public (update-community-member-voting-power 
  (target-member-address principal) 
  (new-assigned-voting-weight uint) 
  (member-verified-status bool))
  (begin
    (asserts! (is-eq tx-sender GOVERNANCE-CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (> new-assigned-voting-weight u0) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    (asserts! (<= new-assigned-voting-weight MAXIMUM-INDIVIDUAL-VOTING-POWER) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    ;; Validate principal is not the zero principal and is a valid address
    (asserts! (not (is-eq target-member-address 'SP000000000000000000002Q6VF78)) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    (ok (map-set community-member-voting-power-registry 
      { member-wallet-address: target-member-address }
      {
        assigned-individual-voting-weight: new-assigned-voting-weight,
        voting-power-assignment-block: stacks-block-height,
        member-verification-status: member-verified-status
      }
    ))
  )
)

(define-public (adjust-minimum-proposal-stake-requirement (new-minimum-stake-amount uint))
  (begin
    (asserts! (is-eq tx-sender GOVERNANCE-CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (> new-minimum-stake-amount u0) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    (ok (var-set minimum-proposal-submission-stake new-minimum-stake-amount))
  )
)

(define-public (modify-standard-voting-period-duration (new-voting-period-duration uint))
  (begin
    (asserts! (is-eq tx-sender GOVERNANCE-CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (and 
      (>= new-voting-period-duration MINIMUM-VOTING-PERIOD-BLOCKS) 
      (<= new-voting-period-duration MAXIMUM-VOTING-PERIOD-BLOCKS)
    ) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    (ok (var-set standard-voting-period-duration new-voting-period-duration))
  )
)

(define-public (toggle-governance-system-operational-status (new-system-status bool))
  (begin
    (asserts! (is-eq tx-sender GOVERNANCE-CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (ok (var-set governance-system-currently-active new-system-status))
  )
)

;; CORE GOVERNANCE FUNCTIONALITY
(define-public (submit-new-community-proposal 
  (proposal-title (string-ascii 100)) 
  (proposal-description (string-ascii 500)))
  (let 
    (
      (new-proposal-identifier (increment-proposal-counter-and-get-next))
      (voting-start-block-height (+ stacks-block-height u1))
      (voting-end-block-height (calculate-voting-period-end-block voting-start-block-height))
      (required-stake-amount (var-get minimum-proposal-submission-stake))
      (proposal-creator-address tx-sender)
    )
    ;; System status validation
    (asserts! (var-get governance-system-currently-active) ERR-FORBIDDEN-ACTION-ATTEMPTED)
    
    ;; Proposal parameter validation
    (asserts! (validate-proposal-submission-parameters proposal-title proposal-description) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    
    ;; Process required stake transfer
    (try! (stx-transfer? required-stake-amount proposal-creator-address (as-contract tx-sender)))
    
    ;; Create comprehensive proposal record
    (map-set community-governance-proposals
      { proposal-unique-identifier: new-proposal-identifier }
      {
        proposal-display-title: proposal-title,
        proposal-detailed-description: proposal-description,
        proposal-creator-address: proposal-creator-address,
        voting-period-start-block-height: voting-start-block-height,
        voting-period-end-block-height: voting-end-block-height,
        total-affirmative-votes-count: u0,
        total-negative-votes-count: u0,
        unique-participants-count: u0,
        proposal-currently-active-status: true,
        creator-submitted-stake-amount: required-stake-amount,
        proposal-creation-block-height: stacks-block-height
      }
    )
    
    ;; Record creator stake information
    (map-set proposal-participant-stake-tracking
      { proposal-unique-identifier: new-proposal-identifier, participant-wallet-address: proposal-creator-address }
      required-stake-amount
    )
    
    (ok new-proposal-identifier)
  )
)

(define-public (cast-community-governance-vote (proposal-identifier uint) (vote-choice-selection bool))
  (begin
    ;; Validate proposal identifier range
    (asserts! (and 
      (> proposal-identifier u0) 
      (< proposal-identifier (var-get next-proposal-unique-identifier))
    ) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    
    (let 
      (
        (validated-proposal-identifier proposal-identifier)
        (voting-participant-address tx-sender)
        (participant-voting-weight (get-member-current-voting-power voting-participant-address))
        (current-proposal-data (unwrap! (get-proposal-comprehensive-details validated-proposal-identifier) ERR-PROPOSAL-NOT-FOUND-IN-SYSTEM))
      )
      ;; Validate voting eligibility and conditions
      (asserts! (check-if-voting-period-currently-active validated-proposal-identifier) ERR-VOTING-PERIOD-HAS-EXPIRED)
      (asserts! (is-none (get-participant-voting-record validated-proposal-identifier voting-participant-address)) ERR-DUPLICATE-VOTE-SUBMISSION-ATTEMPT)
      (asserts! (> participant-voting-weight u0) ERR-INSUFFICIENT-STAKE-BALANCE-ERROR)
      
      ;; Record participant vote with metadata
      (map-set community-member-vote-records
        { proposal-unique-identifier: validated-proposal-identifier, voting-participant-address: voting-participant-address }
        {
          submitted-vote-choice: vote-choice-selection,
          participant-calculated-voting-weight: participant-voting-weight,
          vote-submission-block-height: stacks-block-height,
          vote-submission-timestamp: stacks-block-height
        }
      )
      
      ;; Update proposal vote tallies accordingly
      (map-set community-governance-proposals
        { proposal-unique-identifier: validated-proposal-identifier }
        (merge current-proposal-data
          {
            total-affirmative-votes-count: (if vote-choice-selection 
              (+ (get total-affirmative-votes-count current-proposal-data) participant-voting-weight)
              (get total-affirmative-votes-count current-proposal-data)
            ),
            total-negative-votes-count: (if vote-choice-selection
              (get total-negative-votes-count current-proposal-data)
              (+ (get total-negative-votes-count current-proposal-data) participant-voting-weight)
            ),
            unique-participants-count: (+ (get unique-participants-count current-proposal-data) u1)
          }
        )
      )
      
      (ok true)
    )
  )
)

(define-public (finalize-proposal-voting-process (proposal-identifier uint))
  (begin
    ;; Validate proposal identifier range
    (asserts! (and 
      (> proposal-identifier u0) 
      (< proposal-identifier (var-get next-proposal-unique-identifier))
    ) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    
    (let 
      (
        (validated-proposal-identifier proposal-identifier)
        (proposal-comprehensive-information (unwrap! (get-proposal-comprehensive-details validated-proposal-identifier) ERR-PROPOSAL-NOT-FOUND-IN-SYSTEM))
        (proposal-creator-address (get proposal-creator-address proposal-comprehensive-information))
        (creator-stake-amount (get creator-submitted-stake-amount proposal-comprehensive-information))
        (total-affirmative-votes (get total-affirmative-votes-count proposal-comprehensive-information))
        (total-negative-votes (get total-negative-votes-count proposal-comprehensive-information))
        (unique-participant-count (get unique-participants-count proposal-comprehensive-information))
      )
      ;; Authorization verification
      (asserts! 
        (or 
          (is-eq tx-sender proposal-creator-address)
          (is-eq tx-sender GOVERNANCE-CONTRACT-ADMINISTRATOR)
        ) 
        ERR-UNAUTHORIZED-ACCESS-DENIED
      )
      
      ;; Validate voting period completion
      (asserts! (> stacks-block-height (get voting-period-end-block-height proposal-comprehensive-information)) ERR-ACTIVE-VOTING-STILL-IN-PROGRESS)
      ;; Validate proposal active status
      (asserts! (get proposal-currently-active-status proposal-comprehensive-information) ERR-FORBIDDEN-ACTION-ATTEMPTED)
      
      ;; Deactivate proposal status
      (map-set community-governance-proposals
        { proposal-unique-identifier: validated-proposal-identifier }
        (merge proposal-comprehensive-information { proposal-currently-active-status: false })
      )
      
      ;; Record comprehensive final resolution
      (map-set proposal-final-resolution-records
        { proposal-unique-identifier: validated-proposal-identifier }
        {
          proposal-fully-resolved-status: true,
          final-resolution-block-height: stacks-block-height,
          determined-winning-outcome: (if (> total-affirmative-votes total-negative-votes) "approved" "rejected"),
          total-community-participation: unique-participant-count
        }
      )
      
      ;; Process stake return based on final outcome
      (if (> total-affirmative-votes total-negative-votes)
        ;; Proposal approved - return stake to creator
        (try! (as-contract (stx-transfer? creator-stake-amount tx-sender proposal-creator-address)))
        ;; Proposal rejected - stake remains in contract treasury
        true
      )
      
      (ok true)
    )
  )
)

(define-public (emergency-proposal-termination-procedure (proposal-identifier uint))
  (begin
    ;; Restrict to administrator access only
    (asserts! (is-eq tx-sender GOVERNANCE-CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS-DENIED)
    ;; Validate proposal identifier range
    (asserts! (and 
      (> proposal-identifier u0) 
      (< proposal-identifier (var-get next-proposal-unique-identifier))
    ) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    
    (let 
      (
        (validated-proposal-identifier proposal-identifier)
        (proposal-comprehensive-information (unwrap! (get-proposal-comprehensive-details validated-proposal-identifier) ERR-PROPOSAL-NOT-FOUND-IN-SYSTEM))
        (proposal-creator-address (get proposal-creator-address proposal-comprehensive-information))
        (creator-stake-amount (get creator-submitted-stake-amount proposal-comprehensive-information))
        (unique-participant-count (get unique-participants-count proposal-comprehensive-information))
      )
      
      ;; Validate proposal data integrity
      (asserts! (get proposal-currently-active-status proposal-comprehensive-information) ERR-FORBIDDEN-ACTION-ATTEMPTED)
      (asserts! (> creator-stake-amount u0) ERR-INSUFFICIENT-STAKE-BALANCE-ERROR)
      
      ;; Immediately deactivate proposal
      (map-set community-governance-proposals
        { proposal-unique-identifier: validated-proposal-identifier }
        (merge proposal-comprehensive-information { proposal-currently-active-status: false })
      )
      
      ;; Record emergency resolution status
      (map-set proposal-final-resolution-records
        { proposal-unique-identifier: validated-proposal-identifier }
        {
          proposal-fully-resolved-status: true,
          final-resolution-block-height: stacks-block-height,
          determined-winning-outcome: "terminated",
          total-community-participation: unique-participant-count
        }
      )
      
      ;; Return stake to creator in emergency situations
      (try! (as-contract (stx-transfer? creator-stake-amount tx-sender proposal-creator-address)))
      
      (ok true)
    )
  )
)

(define-public (withdraw-participant-staked-amount (proposal-identifier uint))
  (begin
    ;; Validate proposal identifier range
    (asserts! (and 
      (> proposal-identifier u0) 
      (< proposal-identifier (var-get next-proposal-unique-identifier))
    ) ERR-INVALID-PARAMETER-VALUE-PROVIDED)
    
    (let 
      (
        (validated-proposal-identifier proposal-identifier)
        (stake-withdrawing-participant tx-sender)
        (proposal-comprehensive-information (unwrap! (get-proposal-comprehensive-details validated-proposal-identifier) ERR-PROPOSAL-NOT-FOUND-IN-SYSTEM))
        (participant-staked-amount (get-participant-staked-amount validated-proposal-identifier stake-withdrawing-participant))
      )
      ;; Validate withdrawal eligibility conditions
      (asserts! (not (check-if-voting-period-currently-active validated-proposal-identifier)) ERR-ACTIVE-VOTING-STILL-IN-PROGRESS)
      (asserts! (> participant-staked-amount u0) ERR-INSUFFICIENT-STAKE-BALANCE-ERROR)
      
      ;; Clear participant stake record
      (map-delete proposal-participant-stake-tracking { proposal-unique-identifier: validated-proposal-identifier, participant-wallet-address: stake-withdrawing-participant })
      
      ;; Transfer stake amount back to participant
      (try! (as-contract (stx-transfer? participant-staked-amount tx-sender stake-withdrawing-participant)))
      
      (ok participant-staked-amount)
    )
  )
)

;; CONTRACT INITIALIZATION PROCEDURE
(begin
  ;; Initialize administrator with enhanced voting power and verification
  (map-set community-member-voting-power-registry 
    { member-wallet-address: GOVERNANCE-CONTRACT-ADMINISTRATOR } 
    {
      assigned-individual-voting-weight: ADMINISTRATOR-VOTING-POWER-MULTIPLIER,
      voting-power-assignment-block: stacks-block-height,
      member-verification-status: true
    }
  )
)