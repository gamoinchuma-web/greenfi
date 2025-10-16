;; Greenhouse Crowdfund - Crowdfunding Contract for GreenFi Platform
;; Manages crowdfunding campaigns for tokenized greenhouse projects

;; Contract Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant MIN_FUNDING_GOAL u100000000) ;; 100 STX minimum
(define-constant MAX_FUNDING_GOAL u100000000000) ;; 100,000 STX maximum
(define-constant MIN_CAMPAIGN_DURATION u144) ;; ~1 day in blocks
(define-constant MAX_CAMPAIGN_DURATION u14400) ;; ~100 days in blocks
(define-constant TOKENS_PER_STX u100) ;; 100 greenhouse tokens per 1 STX

;; Error Constants
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_INVALID_AMOUNT (err u2))
(define-constant ERR_CAMPAIGN_NOT_FOUND (err u3))
(define-constant ERR_CAMPAIGN_ENDED (err u4))
(define-constant ERR_CAMPAIGN_NOT_ENDED (err u5))
(define-constant ERR_GOAL_NOT_REACHED (err u6))
(define-constant ERR_ALREADY_CLAIMED (err u7))
(define-constant ERR_MILESTONE_NOT_FOUND (err u8))
(define-constant ERR_MILESTONE_ALREADY_COMPLETED (err u9))
(define-constant ERR_MILESTONE_NOT_READY (err u10))
(define-constant ERR_INSUFFICIENT_FUNDS (err u11))
(define-constant ERR_TRANSFER_FAILED (err u12))
(define-constant ERR_INVALID_MILESTONE (err u13))
(define-constant ERR_PROJECT_NOT_FUNDED (err u14))
(define-constant ERR_ALREADY_INVESTED (err u15))

;; Campaign Status Constants
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_SUCCESSFUL u2)
(define-constant STATUS_FAILED u3)
(define-constant STATUS_CANCELLED u4)

;; Milestone Status Constants
(define-constant MILESTONE_PENDING u1)
(define-constant MILESTONE_COMPLETED u2)
(define-constant MILESTONE_FUNDS_RELEASED u3)

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var contract-balance uint u0)
(define-data-var platform-fee-rate uint u500) ;; 5% platform fee (500 basis points)
(define-data-var total-projects-created uint u0)
(define-data-var total-funds-raised uint u0)

;; Data Maps
(define-map projects uint {
  creator: principal,
  title: (string-ascii 64),
  description: (string-ascii 256),
  funding-goal: uint,
  funding-raised: uint,
  end-block: uint,
  status: uint,
  token-contract: (optional principal),
  created-at: uint
})

(define-map project-investments {project-id: uint, investor: principal} {
  amount: uint,
  tokens-allocated: uint,
  claimed: bool,
  invested-at: uint
})

(define-map project-milestones {project-id: uint, milestone-id: uint} {
  title: (string-ascii 64),
  description: (string-ascii 256),
  funding-percentage: uint,
  status: uint,
  completed-at: (optional uint),
  funds-released: uint
})

(define-map investor-totals principal {
  total-invested: uint,
  projects-count: uint,
  tokens-earned: uint
})

(define-map project-investors uint (list 100 principal))
(define-map project-milestone-count uint uint)

;; Project Creation Functions

;; Create new greenhouse project
(define-public (create-project 
    (title (string-ascii 64))
    (description (string-ascii 256))
    (funding-goal uint)
    (campaign-duration uint)
    (token-contract (optional principal))
  )
  (let ((project-id (var-get next-project-id))
        (end-block (+ stacks-block-height campaign-duration)))
    
    ;; Validation
    (asserts! (>= funding-goal MIN_FUNDING_GOAL) ERR_INVALID_AMOUNT)
    (asserts! (<= funding-goal MAX_FUNDING_GOAL) ERR_INVALID_AMOUNT)
    (asserts! (>= campaign-duration MIN_CAMPAIGN_DURATION) ERR_INVALID_AMOUNT)
    (asserts! (<= campaign-duration MAX_CAMPAIGN_DURATION) ERR_INVALID_AMOUNT)
    
    ;; Create project record
    (map-set projects project-id {
      creator: tx-sender,
      title: title,
      description: description,
      funding-goal: funding-goal,
      funding-raised: u0,
      end-block: end-block,
      status: STATUS_ACTIVE,
      token-contract: token-contract,
      created-at: stacks-block-height
    })
    
    ;; Initialize project data
    (map-set project-investors project-id (list))
    (map-set project-milestone-count project-id u0)
    
    ;; Update global counters
    (var-set next-project-id (+ project-id u1))
    (var-set total-projects-created (+ (var-get total-projects-created) u1))
    
    (print {
      type: "project-created",
      project-id: project-id,
      creator: tx-sender,
      funding-goal: funding-goal,
      end-block: end-block
    })
    
    (ok project-id)
  )
)

;; Add milestone to project
(define-public (add-milestone 
    (project-id uint)
    (title (string-ascii 64))
    (description (string-ascii 256))
    (funding-percentage uint)
  )
  (let ((project (unwrap! (map-get? projects project-id) ERR_CAMPAIGN_NOT_FOUND))
        (milestone-count (default-to u0 (map-get? project-milestone-count project-id)))
        (milestone-id (+ milestone-count u1)))
    
    ;; Validation
    (asserts! (is-eq tx-sender (get creator project)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_ACTIVE) ERR_CAMPAIGN_ENDED)
    (asserts! (<= funding-percentage u100) ERR_INVALID_MILESTONE)
    (asserts! (> funding-percentage u0) ERR_INVALID_MILESTONE)
    
    ;; Create milestone
    (map-set project-milestones {project-id: project-id, milestone-id: milestone-id} {
      title: title,
      description: description,
      funding-percentage: funding-percentage,
      status: MILESTONE_PENDING,
      completed-at: none,
      funds-released: u0
    })
    
    ;; Update milestone count
    (map-set project-milestone-count project-id milestone-id)
    
    (print {
      type: "milestone-added",
      project-id: project-id,
      milestone-id: milestone-id,
      funding-percentage: funding-percentage
    })
    
    (ok milestone-id)
  )
)

;; Investment Functions

;; Invest STX in a project
(define-public (invest-in-project (project-id uint) (stx-amount uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR_CAMPAIGN_NOT_FOUND))
        (existing-investment (map-get? project-investments {project-id: project-id, investor: tx-sender}))
        (current-investors (default-to (list) (map-get? project-investors project-id)))
        (tokens-to-allocate (* stx-amount TOKENS_PER_STX)))
    
    ;; Validation
    (asserts! (> stx-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-eq (get status project) STATUS_ACTIVE) ERR_CAMPAIGN_ENDED)
    (asserts! (< stacks-block-height (get end-block project)) ERR_CAMPAIGN_ENDED)
    (asserts! (is-none existing-investment) ERR_ALREADY_INVESTED)
    
    ;; Transfer STX from investor to contract
    (try! (stx-transfer? stx-amount tx-sender (as-contract tx-sender)))
    
    ;; Record investment
    (map-set project-investments {project-id: project-id, investor: tx-sender} {
      amount: stx-amount,
      tokens-allocated: tokens-to-allocate,
      claimed: false,
      invested-at: stacks-block-height
    })
    
    ;; Update project funding
    (map-set projects project-id 
      (merge project {
        funding-raised: (+ (get funding-raised project) stx-amount)
      })
    )
    
    ;; Add investor to project investor list if not already present
    (map-set project-investors project-id 
      (unwrap-panic (as-max-len? (append current-investors tx-sender) u100))
    )
    
    ;; Update investor totals
    (let ((investor-stats (default-to {total-invested: u0, projects-count: u0, tokens-earned: u0} 
                                     (map-get? investor-totals tx-sender))))
      (map-set investor-totals tx-sender {
        total-invested: (+ (get total-invested investor-stats) stx-amount),
        projects-count: (+ (get projects-count investor-stats) u1),
        tokens-earned: (+ (get tokens-earned investor-stats) tokens-to-allocate)
      })
    )
    
    ;; Update global counter
    (var-set total-funds-raised (+ (var-get total-funds-raised) stx-amount))
    
    (print {
      type: "investment-made",
      project-id: project-id,
      investor: tx-sender,
      amount: stx-amount,
      tokens-allocated: tokens-to-allocate
    })
    
    (ok tokens-to-allocate)
  )
)

;; Finalize campaign (can be called by anyone after end block)
(define-public (finalize-campaign (project-id uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR_CAMPAIGN_NOT_FOUND)))
    
    ;; Validation
    (asserts! (>= stacks-block-height (get end-block project)) ERR_CAMPAIGN_NOT_ENDED)
    (asserts! (is-eq (get status project) STATUS_ACTIVE) ERR_CAMPAIGN_ENDED)
    
    ;; Determine campaign outcome
    (let ((new-status (if (>= (get funding-raised project) (get funding-goal project))
                         STATUS_SUCCESSFUL
                         STATUS_FAILED)))
      
      ;; Update project status
      (map-set projects project-id (merge project {status: new-status}))
      
      (print {
        type: "campaign-finalized",
        project-id: project-id,
        status: new-status,
        funding-raised: (get funding-raised project),
        funding-goal: (get funding-goal project)
      })
      
      (ok new-status)
    )
  )
)

;; Milestone Management Functions

;; Mark milestone as completed (only project creator)
(define-public (complete-milestone (project-id uint) (milestone-id uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR_CAMPAIGN_NOT_FOUND))
        (milestone (unwrap! (map-get? project-milestones {project-id: project-id, milestone-id: milestone-id}) ERR_MILESTONE_NOT_FOUND)))
    
    ;; Validation
    (asserts! (is-eq tx-sender (get creator project)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_SUCCESSFUL) ERR_PROJECT_NOT_FUNDED)
    (asserts! (is-eq (get status milestone) MILESTONE_PENDING) ERR_MILESTONE_ALREADY_COMPLETED)
    
    ;; Mark milestone as completed
    (map-set project-milestones {project-id: project-id, milestone-id: milestone-id}
      (merge milestone {
        status: MILESTONE_COMPLETED,
        completed-at: (some stacks-block-height)
      })
    )
    
    (print {
      type: "milestone-completed",
      project-id: project-id,
      milestone-id: milestone-id,
      completed-at: stacks-block-height
    })
    
    (ok true)
  )
)

;; Release funds for completed milestone (only project creator)
(define-public (release-milestone-funds (project-id uint) (milestone-id uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR_CAMPAIGN_NOT_FOUND))
        (milestone (unwrap! (map-get? project-milestones {project-id: project-id, milestone-id: milestone-id}) ERR_MILESTONE_NOT_FOUND)))
    
    ;; Validation
    (asserts! (is-eq tx-sender (get creator project)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) MILESTONE_COMPLETED) ERR_MILESTONE_NOT_READY)
    (asserts! (is-eq (get funds-released milestone) u0) ERR_ALREADY_CLAIMED)
    
    ;; Calculate funds to release
    (let ((total-raised (get funding-raised project))
          (percentage (get funding-percentage milestone))
          (platform-fee (/ (* total-raised (var-get platform-fee-rate)) u10000))
          (net-raised (- total-raised platform-fee))
          (funds-to-release (/ (* net-raised percentage) u100)))
      
      ;; Transfer funds to project creator
      (try! (as-contract (stx-transfer? funds-to-release tx-sender (get creator project))))
      
      ;; Update milestone
      (map-set project-milestones {project-id: project-id, milestone-id: milestone-id}
        (merge milestone {
          status: MILESTONE_FUNDS_RELEASED,
          funds-released: funds-to-release
        })
      )
      
      (print {
        type: "milestone-funds-released",
        project-id: project-id,
        milestone-id: milestone-id,
        amount: funds-to-release
      })
      
      (ok funds-to-release)
    )
  )
)

;; Refund Functions

;; Claim refund if campaign failed
(define-public (claim-refund (project-id uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR_CAMPAIGN_NOT_FOUND))
        (investment (unwrap! (map-get? project-investments {project-id: project-id, investor: tx-sender}) ERR_UNAUTHORIZED)))
    
    ;; Validation
    (asserts! (is-eq (get status project) STATUS_FAILED) ERR_GOAL_NOT_REACHED)
    (asserts! (not (get claimed investment)) ERR_ALREADY_CLAIMED)
    
    ;; Mark as claimed
    (map-set project-investments {project-id: project-id, investor: tx-sender}
      (merge investment {claimed: true})
    )
    
    ;; Transfer refund
    (let ((refund-amount (get amount investment)))
      (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
      
      (print {
        type: "refund-claimed",
        project-id: project-id,
        investor: tx-sender,
        amount: refund-amount
      })
      
      (ok refund-amount)
    )
  )
)

;; Read-Only Functions

;; Get project information
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

;; Get investment information
(define-read-only (get-investment (project-id uint) (investor principal))
  (map-get? project-investments {project-id: project-id, investor: investor})
)

;; Get milestone information
(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones {project-id: project-id, milestone-id: milestone-id})
)

;; Get investor statistics
(define-read-only (get-investor-stats (investor principal))
  (map-get? investor-totals investor)
)

;; Get project investors list
(define-read-only (get-project-investors (project-id uint))
  (map-get? project-investors project-id)
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  (ok {
    total-projects: (var-get total-projects-created),
    total-funds-raised: (var-get total-funds-raised),
    platform-fee-rate: (var-get platform-fee-rate),
    next-project-id: (var-get next-project-id)
  })
)

;; Calculate potential token allocation for investment
(define-read-only (calculate-token-allocation (stx-amount uint))
  (ok (* stx-amount TOKENS_PER_STX))
)

;; Check if campaign is active
(define-read-only (is-campaign-active (project-id uint))
  (match (map-get? projects project-id)
    project (and 
             (is-eq (get status project) STATUS_ACTIVE)
             (< stacks-block-height (get end-block project))
            )
    false
  )
)

;; Administrative Functions

;; Update platform fee rate (only contract owner)
(define-public (update-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_AMOUNT) ;; Max 10%
    
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

;; Withdraw platform fees (only contract owner)
(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= amount (var-get contract-balance)) ERR_INSUFFICIENT_FUNDS)
    
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER)))
    (var-set contract-balance (- (var-get contract-balance) amount))
    
    (ok true)
  )
)

;; title: greenhouse-crowdfund
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

