;; DECENTRALIZED INNOVATION CHALLENGE PLATFORM
;; A comprehensive smart contract platform for hosting open innovation challenges
;; where organizations can create bounty-based challenges, receive community 
;; submissions, manage expert evaluations, and distribute rewards automatically

;; CONTRACT GOVERNANCE AND CONSTANTS
;; Contract ownership and governance
(define-constant PLATFORM-DEPLOYER-ADDRESS tx-sender)

;; Challenge lifecycle phase constants
(define-constant CHALLENGE-PHASE-ACCEPTING-SUBMISSIONS u1)
(define-constant CHALLENGE-PHASE-EVALUATION-PERIOD u2)
(define-constant CHALLENGE-PHASE-COMPLETED-AND-FINALIZED u3)

;; Evaluation scoring system constraints
(define-constant MINIMUM-ALLOWED-EVALUATION-SCORE u0)
(define-constant MAXIMUM-ALLOWED-EVALUATION-SCORE u100)

;; Default fallback values for safe string handling
(define-constant DEFAULT-CHALLENGE-TITLE-FALLBACK u"Innovation Challenge")
(define-constant DEFAULT-CHALLENGE-DESCRIPTION-FALLBACK u"A comprehensive innovation challenge for creative solutions")
(define-constant DEFAULT-SOLUTION-TITLE-FALLBACK u"Innovative Solution")
(define-constant DEFAULT-SOLUTION-DESCRIPTION-FALLBACK u"A detailed description of an innovative solution approach")
(define-constant DEFAULT-SOLUTION-CONTENT-HASH-FALLBACK "0000000000000000000000000000000000000000000000000000000000000000")
(define-constant DEFAULT-EVALUATION-FEEDBACK-FALLBACK u"Professional evaluation feedback provided")

;; ERROR CODE DEFINITIONS
;; Authorization and access control errors
(define-constant ERR-UNAUTHORIZED-ACCESS-ATTEMPT (err u100))
(define-constant ERR-CHALLENGE-CREATOR-AUTHORIZATION-REQUIRED (err u101))
(define-constant ERR-EVALUATOR-AUTHORIZATION-REQUIRED (err u102))

;; Challenge state and existence errors
(define-constant ERR-CHALLENGE-IDENTIFIER-DOES-NOT-EXIST (err u110))
(define-constant ERR-CHALLENGE-IS-CURRENTLY-INACTIVE (err u111))
(define-constant ERR-CHALLENGE-PHASE-TRANSITION-INVALID (err u112))
(define-constant ERR-CHALLENGE-NOT-IN-REQUIRED-PHASE (err u113))

;; Deadline and timing validation errors
(define-constant ERR-SUBMISSION-DEADLINE-HAS-PASSED (err u120))
(define-constant ERR-EVALUATION-DEADLINE-HAS-PASSED (err u121))
(define-constant ERR-DEADLINE-CONFIGURATION-INVALID (err u122))

;; Submission management errors
(define-constant ERR-SUBMISSION-IDENTIFIER-DOES-NOT-EXIST (err u130))
(define-constant ERR-PARTICIPANT-HAS-ALREADY-SUBMITTED (err u131))
(define-constant ERR-MAXIMUM-SUBMISSIONS-LIMIT-REACHED (err u132))
(define-constant ERR-SUBMISSION-ALREADY-HAS-EVALUATION (err u133))

;; Evaluation system errors
(define-constant ERR-EVALUATION-SCORE-OUT-OF-VALID-RANGE (err u140))
(define-constant ERR-EVALUATION-ALREADY-COMPLETED (err u141))

;; Reward distribution errors
(define-constant ERR-INSUFFICIENT-REWARD-FUNDS-PROVIDED (err u150))
(define-constant ERR-REWARD-ALREADY-CLAIMED-BY-WINNER (err u151))

;; Input validation errors
(define-constant ERR-INVALID-INPUT-DATA-PROVIDED (err u160))
(define-constant ERR-STRING-LENGTH-EXCEEDS-MAXIMUM (err u161))
(define-constant ERR-HASH-FORMAT-INVALID (err u162))

;; GLOBAL STATE VARIABLES
;; Auto-incrementing unique identifiers
(define-data-var next-available-challenge-identifier uint u1)
(define-data-var next-available-submission-identifier uint u1)

;; CORE DATA STRUCTURES AND MAPPINGS
;; Primary challenge registry with comprehensive metadata
(define-map innovation-challenge-registry
    uint ;; unique-challenge-identifier
    {
        challenge-title-text: (string-utf8 100),
        challenge-description-text: (string-utf8 500),
        challenge-creator-principal: principal,
        total-reward-pool-amount: uint,
        submission-deadline-block-height: uint,
        evaluation-deadline-block-height: uint,
        maximum-submissions-allowed: uint,
        current-submission-count: uint,
        current-challenge-phase-status: uint,
        challenge-is-active: bool,
        challenge-creation-block-height: uint
    }
)

;; Solution submission registry with detailed tracking
(define-map solution-submission-registry
    uint ;; unique-submission-identifier
    {
        parent-challenge-identifier: uint,
        submitter-principal-address: principal,
        solution-title-text: (string-utf8 100),
        solution-description-text: (string-utf8 1000),
        solution-content-hash-value: (string-ascii 64),
        submission-block-height: uint,
        final-evaluation-score-value: (optional uint),
        is-winning-submission: bool
    }
)

;; Challenge participation tracking by participant
(define-map challenge-participant-registry
    { challenge-identifier: uint, participant-principal: principal }
    { associated-submission-identifier: uint, participation-is-confirmed: bool }
)

;; Authorized evaluator management system
(define-map authorized-evaluator-registry
    { challenge-identifier: uint, evaluator-principal: principal }
    { authorization-status-active: bool, completed-evaluation-count: uint }
)

;; Detailed evaluation records with feedback
(define-map submission-evaluation-registry
    { submission-identifier: uint, evaluator-principal: principal }
    { awarded-score-value: uint, evaluation-feedback-text: (string-utf8 500), evaluation-block-height: uint }
)

;; Winner reward allocation and claim tracking
(define-map winner-reward-allocation-registry
    { challenge-identifier: uint, winner-principal: principal }
    { allocated-reward-amount: uint, reward-has-been-claimed: bool }
)

;; Safe input validation and storage system
(define-map validated-string-input-storage
    { input-type-category: (string-ascii 20), input-identifier: uint }
    { validated-content-text: (string-utf8 1000) }
)

(define-map validated-hash-input-storage
    uint
    { validated-hash-value: (string-ascii 64) }
)

;; VALIDATION AND UTILITY FUNCTIONS
;; Verify challenge creator authorization
(define-private (validate-challenge-creator-has-authority (challenge-identifier uint))
    (match (map-get? innovation-challenge-registry challenge-identifier)
        challenge-data-record (is-eq tx-sender (get challenge-creator-principal challenge-data-record))
        false
    )
)

;; Confirm challenge exists and is active
(define-private (validate-challenge-exists-and-is-active (challenge-identifier uint))
    (match (map-get? innovation-challenge-registry challenge-identifier)
        challenge-data-record (get challenge-is-active challenge-data-record)
        false
    )
)

;; Check if submission window is still open
(define-private (validate-submission-window-is-open (challenge-identifier uint))
    (match (map-get? innovation-challenge-registry challenge-identifier)
        challenge-data-record (< burn-block-height (get submission-deadline-block-height challenge-data-record))
        false
    )
)

;; Check if evaluation window is still open
(define-private (validate-evaluation-window-is-open (challenge-identifier uint))
    (match (map-get? innovation-challenge-registry challenge-identifier)
        challenge-data-record (< burn-block-height (get evaluation-deadline-block-height challenge-data-record))
        false
    )
)

;; Safely retrieve challenge data with error handling
(define-private (fetch-challenge-data-with-validation (challenge-identifier uint))
    (ok (unwrap! (map-get? innovation-challenge-registry challenge-identifier) ERR-CHALLENGE-IDENTIFIER-DOES-NOT-EXIST))
)

;; Safely retrieve submission data with error handling
(define-private (fetch-submission-data-with-validation (submission-identifier uint))
    (ok (unwrap! (map-get? solution-submission-registry submission-identifier) ERR-SUBMISSION-IDENTIFIER-DOES-NOT-EXIST))
)

;; Validate evaluation score is within acceptable range
(define-private (validate-evaluation-score-is-in-range (score-value uint))
    (and (>= score-value MINIMUM-ALLOWED-EVALUATION-SCORE) (<= score-value MAXIMUM-ALLOWED-EVALUATION-SCORE))
)

;; SAFE INPUT STORAGE AND RETRIEVAL SYSTEM
;; Store and validate user text input safely
(define-private (store-validated-text-input 
    (input-type-category (string-ascii 20)) 
    (input-identifier uint) 
    (user-input-text (string-utf8 1000))
)
    (begin
        (asserts! (> (len user-input-text) u0) ERR-INVALID-INPUT-DATA-PROVIDED)
        (map-set validated-string-input-storage 
            { input-type-category: input-type-category, input-identifier: input-identifier } 
            { validated-content-text: user-input-text }
        )
        (ok true)
    )
)

;; Store and validate hash input safely
(define-private (store-validated-hash-input (input-identifier uint) (user-hash-value (string-ascii 64)))
    (begin
        (asserts! (is-eq (len user-hash-value) u64) ERR-HASH-FORMAT-INVALID)
        (map-set validated-hash-input-storage input-identifier { validated-hash-value: user-hash-value })
        (ok true)
    )
)

;; Retrieve safe validated challenge title (100 char limit)
(define-private (get-safe-challenge-title-text (input-identifier uint))
    (unwrap-panic (as-max-len? 
        (default-to DEFAULT-CHALLENGE-TITLE-FALLBACK
            (get validated-content-text 
                (map-get? validated-string-input-storage 
                    { input-type-category: "challenge-title", input-identifier: input-identifier }
                )
            )
        ) 
        u100
    ))
)

;; Retrieve safe validated challenge description (500 char limit)
(define-private (get-safe-challenge-description-text (input-identifier uint))
    (unwrap-panic (as-max-len? 
        (default-to DEFAULT-CHALLENGE-DESCRIPTION-FALLBACK
            (get validated-content-text 
                (map-get? validated-string-input-storage 
                    { input-type-category: "challenge-desc", input-identifier: input-identifier }
                )
            )
        ) 
        u500
    ))
)

;; Retrieve safe validated solution title (100 char limit)
(define-private (get-safe-solution-title-text (input-identifier uint))
    (unwrap-panic (as-max-len? 
        (default-to DEFAULT-SOLUTION-TITLE-FALLBACK
            (get validated-content-text 
                (map-get? validated-string-input-storage 
                    { input-type-category: "solution-title", input-identifier: input-identifier }
                )
            )
        ) 
        u100
    ))
)

;; Retrieve safe validated evaluation feedback (500 char limit)
(define-private (get-safe-evaluation-feedback-text (input-identifier uint))
    (unwrap-panic (as-max-len? 
        (default-to DEFAULT-EVALUATION-FEEDBACK-FALLBACK
            (get validated-content-text 
                (map-get? validated-string-input-storage 
                    { input-type-category: "eval-feedback", input-identifier: input-identifier }
                )
            )
        ) 
        u500
    ))
)

;; Retrieve safe validated solution description (1000 char limit)
(define-private (get-safe-solution-description-text (input-identifier uint))
    (default-to DEFAULT-SOLUTION-DESCRIPTION-FALLBACK
        (get validated-content-text 
            (map-get? validated-string-input-storage 
                { input-type-category: "solution-desc", input-identifier: input-identifier }
            )
        )
    )
)

;; Retrieve safe validated hash value
(define-private (get-safe-hash-value (input-identifier uint))
    (default-to DEFAULT-SOLUTION-CONTENT-HASH-FALLBACK
        (get validated-hash-value (map-get? validated-hash-input-storage input-identifier))
    )
)

;; CHALLENGE LIFECYCLE MANAGEMENT
;; Create new innovation challenge with comprehensive validation
(define-public (create-new-innovation-challenge 
    (challenge-title-text (string-utf8 100))
    (challenge-description-text (string-utf8 500))
    (reward-pool-amount uint)
    (submission-deadline-block-height uint)
    (evaluation-deadline-block-height uint)
    (maximum-submissions-allowed uint)
)
    (let (
        (new-challenge-identifier (var-get next-available-challenge-identifier))
    )
        ;; Comprehensive input and configuration validation
        (asserts! (> reward-pool-amount u0) ERR-INSUFFICIENT-REWARD-FUNDS-PROVIDED)
        (asserts! (> submission-deadline-block-height burn-block-height) ERR-SUBMISSION-DEADLINE-HAS-PASSED)
        (asserts! (> evaluation-deadline-block-height submission-deadline-block-height) ERR-DEADLINE-CONFIGURATION-INVALID)
        (asserts! (> maximum-submissions-allowed u0) ERR-CHALLENGE-PHASE-TRANSITION-INVALID)
        (asserts! (> (len challenge-title-text) u0) ERR-INVALID-INPUT-DATA-PROVIDED)
        (asserts! (> (len challenge-description-text) u0) ERR-INVALID-INPUT-DATA-PROVIDED)
        (asserts! (<= (len challenge-title-text) u100) ERR-STRING-LENGTH-EXCEEDS-MAXIMUM)
        (asserts! (<= (len challenge-description-text) u500) ERR-STRING-LENGTH-EXCEEDS-MAXIMUM)
        
        ;; Store validated inputs using safe storage system
        (try! (store-validated-text-input "challenge-title" new-challenge-identifier challenge-title-text))
        (try! (store-validated-text-input "challenge-desc" new-challenge-identifier challenge-description-text))
        
        ;; Transfer reward funds to contract custody for security
        (try! (stx-transfer? reward-pool-amount tx-sender (as-contract tx-sender)))
        
        ;; Initialize comprehensive challenge record with safe data retrieval
        (map-set innovation-challenge-registry new-challenge-identifier {
            challenge-title-text: (get-safe-challenge-title-text new-challenge-identifier),
            challenge-description-text: (get-safe-challenge-description-text new-challenge-identifier),
            challenge-creator-principal: tx-sender,
            total-reward-pool-amount: reward-pool-amount,
            submission-deadline-block-height: submission-deadline-block-height,
            evaluation-deadline-block-height: evaluation-deadline-block-height,
            maximum-submissions-allowed: maximum-submissions-allowed,
            current-submission-count: u0,
            current-challenge-phase-status: CHALLENGE-PHASE-ACCEPTING-SUBMISSIONS,
            challenge-is-active: true,
            challenge-creation-block-height: burn-block-height
        })
        
        ;; Increment global challenge identifier counter
        (var-set next-available-challenge-identifier (+ new-challenge-identifier u1))
        
        (ok new-challenge-identifier)
    )
)

;; Transition challenge from submission phase to evaluation phase
(define-public (transition-challenge-to-evaluation-phase (challenge-identifier uint))
    (let (
        (challenge-data-record (try! (fetch-challenge-data-with-validation challenge-identifier)))
    )
        ;; Validate authorization and current state
        (asserts! (validate-challenge-creator-has-authority challenge-identifier) ERR-CHALLENGE-CREATOR-AUTHORIZATION-REQUIRED)
        (asserts! (get challenge-is-active challenge-data-record) ERR-CHALLENGE-IS-CURRENTLY-INACTIVE)
        (asserts! (>= burn-block-height (get submission-deadline-block-height challenge-data-record)) ERR-CHALLENGE-NOT-IN-REQUIRED-PHASE)
        
        ;; Update challenge phase status
        (map-set innovation-challenge-registry challenge-identifier
            (merge challenge-data-record { current-challenge-phase-status: CHALLENGE-PHASE-EVALUATION-PERIOD })
        )
        
        (ok true)
    )
)

;; Finalize challenge and designate winning submissions
(define-public (finalize-challenge-and-designate-winners 
    (challenge-identifier uint) 
    (winning-submission-identifier-list (list 10 uint))
)
    (let (
        (challenge-data-record (try! (fetch-challenge-data-with-validation challenge-identifier)))
        (total-winner-count (len winning-submission-identifier-list))
        (reward-amount-per-winner (/ (get total-reward-pool-amount challenge-data-record) total-winner-count))
    )
        ;; Comprehensive validation for finalization
        (asserts! (validate-challenge-creator-has-authority challenge-identifier) ERR-CHALLENGE-CREATOR-AUTHORIZATION-REQUIRED)
        (asserts! (get challenge-is-active challenge-data-record) ERR-CHALLENGE-IS-CURRENTLY-INACTIVE)
        (asserts! (>= burn-block-height (get evaluation-deadline-block-height challenge-data-record)) ERR-EVALUATION-DEADLINE-HAS-PASSED)
        (asserts! (> total-winner-count u0) ERR-CHALLENGE-PHASE-TRANSITION-INVALID)
        
        ;; Update challenge to completed and finalized state
        (map-set innovation-challenge-registry challenge-identifier
            (merge challenge-data-record { current-challenge-phase-status: CHALLENGE-PHASE-COMPLETED-AND-FINALIZED })
        )
        
        ;; Process each winning submission designation
        (fold process-individual-winner-designation 
            winning-submission-identifier-list 
            { challenge-identifier: challenge-identifier, reward-amount-per-winner: reward-amount-per-winner }
        )
        
        (ok true)
    )
)

;; Helper function to process individual winner designations
(define-private (process-individual-winner-designation 
    (submission-identifier uint) 
    (processing-context { challenge-identifier: uint, reward-amount-per-winner: uint })
)
    (match (map-get? solution-submission-registry submission-identifier)
        submission-data-record (begin
            ;; Mark submission as winning entry
            (map-set solution-submission-registry submission-identifier
                (merge submission-data-record { is-winning-submission: true })
            )
            
            ;; Allocate reward for winner to claim later
            (map-set winner-reward-allocation-registry 
                { 
                    challenge-identifier: (get challenge-identifier processing-context), 
                    winner-principal: (get submitter-principal-address submission-data-record) 
                }
                { 
                    allocated-reward-amount: (get reward-amount-per-winner processing-context), 
                    reward-has-been-claimed: false 
                }
            )
            processing-context
        )
        processing-context
    )
)

;; SUBMISSION MANAGEMENT SYSTEM
;; Submit innovative solution to active challenge
(define-public (submit-solution-to-challenge
    (target-challenge-identifier uint)
    (solution-title-text (string-utf8 100))
    (solution-description-text (string-utf8 1000))
    (solution-content-hash-value (string-ascii 64))
)
    (let (
        (challenge-data-record (try! (fetch-challenge-data-with-validation target-challenge-identifier)))
        (new-submission-identifier (var-get next-available-submission-identifier))
        (participant-registry-key { challenge-identifier: target-challenge-identifier, participant-principal: tx-sender })
    )
        ;; Comprehensive submission validation
        (asserts! (get challenge-is-active challenge-data-record) ERR-CHALLENGE-IS-CURRENTLY-INACTIVE)
        (asserts! (validate-submission-window-is-open target-challenge-identifier) ERR-SUBMISSION-DEADLINE-HAS-PASSED)
        (asserts! (< (get current-submission-count challenge-data-record) (get maximum-submissions-allowed challenge-data-record)) ERR-MAXIMUM-SUBMISSIONS-LIMIT-REACHED)
        (asserts! (is-none (map-get? challenge-participant-registry participant-registry-key)) ERR-PARTICIPANT-HAS-ALREADY-SUBMITTED)
        (asserts! (> (len solution-title-text) u0) ERR-INVALID-INPUT-DATA-PROVIDED)
        (asserts! (> (len solution-description-text) u0) ERR-INVALID-INPUT-DATA-PROVIDED)
        (asserts! (is-eq (len solution-content-hash-value) u64) ERR-HASH-FORMAT-INVALID)
        (asserts! (<= (len solution-title-text) u100) ERR-STRING-LENGTH-EXCEEDS-MAXIMUM)
        (asserts! (<= (len solution-description-text) u1000) ERR-STRING-LENGTH-EXCEEDS-MAXIMUM)
        
        ;; Store validated inputs using safe storage system
        (try! (store-validated-text-input "solution-title" new-submission-identifier solution-title-text))
        (try! (store-validated-text-input "solution-desc" new-submission-identifier solution-description-text))
        (try! (store-validated-hash-input new-submission-identifier solution-content-hash-value))
        
        ;; Create comprehensive submission record with safe data retrieval
        (map-set solution-submission-registry new-submission-identifier {
            parent-challenge-identifier: target-challenge-identifier,
            submitter-principal-address: tx-sender,
            solution-title-text: (get-safe-solution-title-text new-submission-identifier),
            solution-description-text: (get-safe-solution-description-text new-submission-identifier),
            solution-content-hash-value: (get-safe-hash-value new-submission-identifier),
            submission-block-height: burn-block-height,
            final-evaluation-score-value: none,
            is-winning-submission: false
        })
        
        ;; Register participant in challenge registry
        (map-set challenge-participant-registry participant-registry-key {
            associated-submission-identifier: new-submission-identifier,
            participation-is-confirmed: true
        })
        
        ;; Update challenge submission statistics
        (map-set innovation-challenge-registry target-challenge-identifier
            (merge challenge-data-record { current-submission-count: (+ (get current-submission-count challenge-data-record) u1) })
        )
        
        ;; Increment global submission identifier counter
        (var-set next-available-submission-identifier (+ new-submission-identifier u1))
        
        (ok new-submission-identifier)
    )
)

;; EVALUATION SYSTEM MANAGEMENT
;; Authorize expert evaluator for specific challenge
(define-public (authorize-evaluator-for-challenge (challenge-identifier uint) (evaluator-principal-address principal))
    (let (
        (challenge-data-record (try! (fetch-challenge-data-with-validation challenge-identifier)))
        (evaluator-registry-key { challenge-identifier: challenge-identifier, evaluator-principal: evaluator-principal-address })
    )
        ;; Validate authorization to add evaluators
        (asserts! (validate-challenge-creator-has-authority challenge-identifier) ERR-CHALLENGE-CREATOR-AUTHORIZATION-REQUIRED)
        (asserts! (get challenge-is-active challenge-data-record) ERR-CHALLENGE-IS-CURRENTLY-INACTIVE)
        
        ;; Register authorized evaluator in system
        (map-set authorized-evaluator-registry evaluator-registry-key {
            authorization-status-active: true,
            completed-evaluation-count: u0
        })
        
        (ok true)
    )
)

;; Submit comprehensive evaluation for solution submission
(define-public (submit-evaluation-for-solution
    (submission-identifier uint)
    (awarded-score-value uint)
    (evaluation-feedback-text (string-utf8 500))
)
    (let (
        ;; Create safe submission identifier to prevent invalid references
        (safe-submission-identifier (if (> submission-identifier u0) submission-identifier u1))
        (submission-data-record (try! (fetch-submission-data-with-validation safe-submission-identifier)))
        (parent-challenge-identifier (get parent-challenge-identifier submission-data-record))
        (challenge-data-record (try! (fetch-challenge-data-with-validation parent-challenge-identifier)))
        (evaluator-authorization-key { challenge-identifier: parent-challenge-identifier, evaluator-principal: tx-sender })
        (evaluation-registry-key { submission-identifier: safe-submission-identifier, evaluator-principal: tx-sender })
        ;; Create safe feedback identifier using block height and evaluator data
        (safe-feedback-identifier (+ burn-block-height (len (unwrap-panic (to-consensus-buff? tx-sender)))))
    )
        ;; Comprehensive evaluation validation
        (asserts! 
            (default-to false (get authorization-status-active (map-get? authorized-evaluator-registry evaluator-authorization-key))) 
            ERR-EVALUATOR-AUTHORIZATION-REQUIRED
        )
        (asserts! (validate-evaluation-window-is-open parent-challenge-identifier) ERR-EVALUATION-DEADLINE-HAS-PASSED)
        (asserts! (validate-evaluation-score-is-in-range awarded-score-value) ERR-EVALUATION-SCORE-OUT-OF-VALID-RANGE)
        (asserts! (is-none (map-get? submission-evaluation-registry evaluation-registry-key)) ERR-EVALUATION-ALREADY-COMPLETED)
        (asserts! (> (len evaluation-feedback-text) u0) ERR-INVALID-INPUT-DATA-PROVIDED)
        (asserts! (<= (len evaluation-feedback-text) u500) ERR-STRING-LENGTH-EXCEEDS-MAXIMUM)
        
        ;; Store validated feedback using safe storage system
        (try! (store-validated-text-input "eval-feedback" safe-feedback-identifier evaluation-feedback-text))
        
        ;; Record comprehensive evaluation with safe data retrieval
        (map-set submission-evaluation-registry evaluation-registry-key {
            awarded-score-value: awarded-score-value,
            evaluation-feedback-text: (get-safe-evaluation-feedback-text safe-feedback-identifier),
            evaluation-block-height: burn-block-height
        })
        
        ;; Update evaluator completion statistics
        (match (map-get? authorized-evaluator-registry evaluator-authorization-key)
            evaluator-data-record (map-set authorized-evaluator-registry evaluator-authorization-key
                (merge evaluator-data-record { completed-evaluation-count: (+ (get completed-evaluation-count evaluator-data-record) u1) })
            )
            false ;; Should not occur due to authorization validation above
        )
        
        (ok true)
    )
)

;; REWARD DISTRIBUTION SYSTEM
;; Claim allocated reward for winning submission
(define-public (claim-winner-reward-allocation (challenge-identifier uint))
    (let (
        (challenge-data-record (try! (fetch-challenge-data-with-validation challenge-identifier)))
        (reward-allocation-key { challenge-identifier: challenge-identifier, winner-principal: tx-sender })
        (reward-allocation-record (unwrap! (map-get? winner-reward-allocation-registry reward-allocation-key) ERR-REWARD-ALREADY-CLAIMED-BY-WINNER))
    )
        ;; Validate reward claim eligibility
        (asserts! (not (get reward-has-been-claimed reward-allocation-record)) ERR-REWARD-ALREADY-CLAIMED-BY-WINNER)
        (asserts! (is-eq (get current-challenge-phase-status challenge-data-record) CHALLENGE-PHASE-COMPLETED-AND-FINALIZED) ERR-CHALLENGE-NOT-IN-REQUIRED-PHASE)
        
        ;; Execute secure reward transfer from contract custody
        (try! (as-contract (stx-transfer? (get allocated-reward-amount reward-allocation-record) tx-sender tx-sender)))
        
        ;; Update claim status to prevent double claiming
        (map-set winner-reward-allocation-registry reward-allocation-key
            (merge reward-allocation-record { reward-has-been-claimed: true })
        )
        
        (ok (get allocated-reward-amount reward-allocation-record))
    )
)

;; PUBLIC QUERY AND INFORMATION RETRIEVAL FUNCTIONS
;; Retrieve comprehensive challenge information and metadata
(define-read-only (get-complete-challenge-information (challenge-identifier uint))
    (map-get? innovation-challenge-registry challenge-identifier)
)

;; Retrieve detailed submission information and metadata
(define-read-only (get-complete-submission-information (submission-identifier uint))
    (map-get? solution-submission-registry submission-identifier)
)

;; Verify if participant has submitted to specific challenge
(define-read-only (check-participant-submission-status (challenge-identifier uint) (participant-principal-address principal))
    (default-to false 
        (get participation-is-confirmed 
            (map-get? challenge-participant-registry 
                { challenge-identifier: challenge-identifier, participant-principal: participant-principal-address }
            )
        )
    )
)

;; Retrieve specific evaluation details and feedback
(define-read-only (get-evaluation-details-and-feedback (submission-identifier uint) (evaluator-principal-address principal))
    (map-get? submission-evaluation-registry 
        { submission-identifier: submission-identifier, evaluator-principal: evaluator-principal-address }
    )
)

;; Check if participant is eligible to claim reward
(define-read-only (check-winner-reward-claim-eligibility (challenge-identifier uint) (participant-principal-address principal))
    (match (map-get? winner-reward-allocation-registry 
        { challenge-identifier: challenge-identifier, winner-principal: participant-principal-address }
    )
        reward-allocation-record (and 
            (> (get allocated-reward-amount reward-allocation-record) u0) 
            (not (get reward-has-been-claimed reward-allocation-record))
        )
        false
    )
)

;; Verify evaluator authorization status for challenge
(define-read-only (check-evaluator-authorization-status (challenge-identifier uint) (evaluator-principal-address principal))
    (default-to false
        (get authorization-status-active
            (map-get? authorized-evaluator-registry 
                { challenge-identifier: challenge-identifier, evaluator-principal: evaluator-principal-address }
            )
        )
    )
)

;; Get comprehensive platform statistics and metrics
(define-read-only (get-platform-statistics-and-metrics)
    {
        platform-version-number: "2.1.0",
        contract-deployer-address: PLATFORM-DEPLOYER-ADDRESS,
        total-challenges-created-count: (- (var-get next-available-challenge-identifier) u1),
        total-submissions-received-count: (- (var-get next-available-submission-identifier) u1)
    }
)