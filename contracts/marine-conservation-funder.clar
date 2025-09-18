;; Marine Conservation Funder Contract
;; Manages token rewards, research funding, corporate partnerships, and conservation project allocation

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u400))
(define-constant ERR_INSUFFICIENT_FUNDS (err u401))
(define-constant ERR_PROJECT_NOT_FOUND (err u402))
(define-constant ERR_INVALID_AMOUNT (err u403))
(define-constant ERR_PARTNERSHIP_NOT_FOUND (err u404))
(define-constant ERR_ALREADY_FUNDED (err u405))
(define-constant ERR_INVALID_PARAMETERS (err u406))
(define-constant ERR_TOKEN_TRANSFER_FAILED (err u407))

;; Token reward rates (tokens per kg of waste)
(define-constant BASE_REWARD_RATE u10)      ;; 10 tokens per kg
(define-constant PLASTIC_BOTTLES_MULTIPLIER u15)  ;; 1.5x multiplier
(define-constant FISHING_GEAR_MULTIPLIER u20)     ;; 2.0x multiplier
(define-constant MICROPLASTICS_MULTIPLIER u25)    ;; 2.5x multiplier

;; Funding allocation percentages (in basis points)
(define-constant RESEARCH_ALLOCATION_BPS u4000)    ;; 40% to research
(define-constant CONSERVATION_ALLOCATION_BPS u3500) ;; 35% to conservation projects
(define-constant REWARDS_ALLOCATION_BPS u2000)     ;; 20% to token rewards
(define-constant OPERATIONS_ALLOCATION_BPS u500)   ;; 5% to operations

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-partnership-id uint u1)
(define-data-var next-grant-id uint u1)
(define-data-var total-funding-pool uint u0)
(define-data-var total-tokens-distributed uint u0)
(define-data-var research-fund-balance uint u0)
(define-data-var conservation-fund-balance uint u0)
(define-data-var operations-fund-balance uint u0)

;; Data Maps
(define-map conservation-projects
  { project-id: uint }
  {
    project-manager: principal,
    project-name: (string-ascii 200),
    description: (string-ascii 500),
    funding-goal: uint,
    current-funding: uint,
    project-type: (string-ascii 50),
    target-region: (string-ascii 100),
    estimated-duration: uint,
    milestones: (list 10 (string-ascii 150)),
    project-status: (string-ascii 20),
    creation-block: uint,
    completion-block: uint
  }
)

(define-map corporate-partnerships
  { partnership-id: uint }
  {
    company-representative: principal,
    company-name: (string-ascii 100),
    partnership-type: (string-ascii 30),
    total-committed: uint,
    total-contributed: uint,
    focus-areas: (list 5 (string-ascii 50)),
    partnership-status: (string-ascii 20),
    start-date: uint,
    end-date: uint,
    impact-metrics: (string-ascii 300)
  }
)

(define-map research-grants
  { grant-id: uint }
  {
    researcher: principal,
    institution: (string-ascii 150),
    research-title: (string-ascii 200),
    research-description: (string-ascii 500),
    grant-amount: uint,
    research-duration: uint,
    research-category: (string-ascii 50),
    expected-outcomes: (string-ascii 400),
    grant-status: (string-ascii 20),
    application-block: uint,
    approval-block: uint
  }
)

(define-map token-rewards
  { recipient: principal, activity-reference: uint }
  {
    base-amount: uint,
    bonus-amount: uint,
    total-tokens: uint,
    waste-type: uint,
    waste-quantity: uint,
    reward-multiplier: uint,
    distribution-block: uint,
    claimed: bool
  }
)

(define-map project-funding
  { project-id: uint, funder: principal }
  {
    amount-funded: uint,
    funding-type: (string-ascii 30),
    funding-block: uint,
    conditions: (string-ascii 200)
  }
)

(define-map volunteer-balances
  { volunteer: principal }
  {
    available-tokens: uint,
    total-earned: uint,
    total-redeemed: uint,
    last-activity: uint
  }
)

(define-map impact-metrics
  { metric-type: (string-ascii 50), time-period: uint }
  {
    metric-value: uint,
    measurement-unit: (string-ascii 20),
    data-source: (string-ascii 100),
    verification-status: (string-ascii 20),
    last-updated: uint
  }
)

(define-map milestone-tracking
  { project-id: uint, milestone-index: uint }
  {
    milestone-description: (string-ascii 150),
    target-date: uint,
    completion-date: uint,
    completion-status: (string-ascii 20),
    verification-notes: (string-ascii 300),
    verified-by: (optional principal)
  }
)

;; Helper Functions
(define-private (calculate-token-reward (waste-type uint) (quantity uint))
  (let 
    (
      (base-reward (* quantity BASE_REWARD_RATE))
      (multiplier (if (is-eq waste-type u1) PLASTIC_BOTTLES_MULTIPLIER
                    (if (is-eq waste-type u3) FISHING_GEAR_MULTIPLIER
                      (if (is-eq waste-type u4) MICROPLASTICS_MULTIPLIER
                        u10))))
    )
    (* base-reward (/ multiplier u10))
  )
)

(define-private (allocate-funding (total-amount uint))
  (let 
    (
      (research-allocation (/ (* total-amount RESEARCH_ALLOCATION_BPS) u10000))
      (conservation-allocation (/ (* total-amount CONSERVATION_ALLOCATION_BPS) u10000))
      (operations-allocation (/ (* total-amount OPERATIONS_ALLOCATION_BPS) u10000))
    )
    (begin
      (var-set research-fund-balance (+ (var-get research-fund-balance) research-allocation))
      (var-set conservation-fund-balance (+ (var-get conservation-fund-balance) conservation-allocation))
      (var-set operations-fund-balance (+ (var-get operations-fund-balance) operations-allocation))
      true
    )
  )
)

;; Public Functions

;; Add funding to the pool (corporate contributions)
(define-public (contribute-funding (amount uint))
  (begin
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Allocate funding across categories
    (allocate-funding amount)
    
    ;; Update total funding pool
    (var-set total-funding-pool (+ (var-get total-funding-pool) amount))
    
    (ok amount)
  )
)

;; Create conservation project
(define-public (create-conservation-project
  (project-name (string-ascii 200))
  (description (string-ascii 500))
  (funding-goal uint)
  (project-type (string-ascii 50))
  (target-region (string-ascii 100))
  (estimated-duration uint)
  (milestones (list 10 (string-ascii 150)))
)
  (let 
    (
      (project-id (var-get next-project-id))
      (project-manager tx-sender)
    )
    (asserts! (> funding-goal u0) ERR_INVALID_AMOUNT)
    (asserts! (> estimated-duration u0) ERR_INVALID_PARAMETERS)
    
    (map-set conservation-projects
      { project-id: project-id }
      {
        project-manager: project-manager,
        project-name: project-name,
        description: description,
        funding-goal: funding-goal,
        current-funding: u0,
        project-type: project-type,
        target-region: target-region,
        estimated-duration: estimated-duration,
        milestones: milestones,
        project-status: "PROPOSED",
        creation-block: burn-block-height,
        completion-block: u0
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Fund conservation project
(define-public (fund-conservation-project
  (project-id uint)
  (funding-amount uint)
  (funding-type (string-ascii 30))
  (conditions (string-ascii 200))
)
  (begin
    (asserts! (> funding-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-some (map-get? conservation-projects { project-id: project-id })) ERR_PROJECT_NOT_FOUND)
    
    ;; Check if conservation fund has enough balance
    (asserts! (<= funding-amount (var-get conservation-fund-balance)) ERR_INSUFFICIENT_FUNDS)
    
    ;; Update project funding
    (match (map-get? conservation-projects { project-id: project-id })
      project-data
      (begin
        (map-set conservation-projects
          { project-id: project-id }
          (merge project-data 
            {
              current-funding: (+ (get current-funding project-data) funding-amount),
              project-status: "FUNDED"
            }
          )
        )
        
        ;; Record funding transaction
        (map-set project-funding
          { project-id: project-id, funder: tx-sender }
          {
            amount-funded: funding-amount,
            funding-type: funding-type,
            funding-block: burn-block-height,
            conditions: conditions
          }
        )
        
        ;; Transfer funds to project manager
        (try! (as-contract (stx-transfer? funding-amount tx-sender (get project-manager project-data))))
        
        ;; Update conservation fund balance
        (var-set conservation-fund-balance (- (var-get conservation-fund-balance) funding-amount))
        
        (ok funding-amount)
      )
      ERR_PROJECT_NOT_FOUND
    )
  )
)

;; Apply for research grant
(define-public (apply-for-research-grant
  (institution (string-ascii 150))
  (research-title (string-ascii 200))
  (research-description (string-ascii 500))
  (grant-amount uint)
  (research-duration uint)
  (research-category (string-ascii 50))
  (expected-outcomes (string-ascii 400))
)
  (let 
    (
      (grant-id (var-get next-grant-id))
      (researcher tx-sender)
    )
    (asserts! (> grant-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> research-duration u0) ERR_INVALID_PARAMETERS)
    
    (map-set research-grants
      { grant-id: grant-id }
      {
        researcher: researcher,
        institution: institution,
        research-title: research-title,
        research-description: research-description,
        grant-amount: grant-amount,
        research-duration: research-duration,
        research-category: research-category,
        expected-outcomes: expected-outcomes,
        grant-status: "APPLIED",
        application-block: burn-block-height,
        approval-block: u0
      }
    )
    
    (var-set next-grant-id (+ grant-id u1))
    (ok grant-id)
  )
)

;; Approve research grant (admin only)
(define-public (approve-research-grant (grant-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? research-grants { grant-id: grant-id })) ERR_PROJECT_NOT_FOUND)
    
    (match (map-get? research-grants { grant-id: grant-id })
      grant-data
      (begin
        (asserts! (<= (get grant-amount grant-data) (var-get research-fund-balance)) ERR_INSUFFICIENT_FUNDS)
        
        (map-set research-grants
          { grant-id: grant-id }
          (merge grant-data 
            {
              grant-status: "APPROVED",
              approval-block: burn-block-height
            }
          )
        )
        
        ;; Transfer grant funds
        (try! (as-contract (stx-transfer? (get grant-amount grant-data) tx-sender (get researcher grant-data))))
        
        ;; Update research fund balance
        (var-set research-fund-balance (- (var-get research-fund-balance) (get grant-amount grant-data)))
        
        (ok true)
      )
      ERR_PROJECT_NOT_FOUND
    )
  )
)

;; Distribute token rewards for cleanup activity
(define-public (distribute-token-reward
  (recipient principal)
  (activity-reference uint)
  (waste-type uint)
  (waste-quantity uint)
)
  (let 
    (
      (token-amount (calculate-token-reward waste-type waste-quantity))
      (bonus-amount (if (> waste-quantity u100) (/ token-amount u10) u0))
      (total-reward (+ token-amount bonus-amount))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (> waste-quantity u0) ERR_INVALID_AMOUNT)
    
    ;; Record token reward
    (map-set token-rewards
      { recipient: recipient, activity-reference: activity-reference }
      {
        base-amount: token-amount,
        bonus-amount: bonus-amount,
        total-tokens: total-reward,
        waste-type: waste-type,
        waste-quantity: waste-quantity,
        reward-multiplier: (if (is-eq waste-type u1) PLASTIC_BOTTLES_MULTIPLIER
                           (if (is-eq waste-type u3) FISHING_GEAR_MULTIPLIER
                             (if (is-eq waste-type u4) MICROPLASTICS_MULTIPLIER u10))),
        distribution-block: burn-block-height,
        claimed: false
      }
    )
    
    ;; Update volunteer balance
    (match (map-get? volunteer-balances { volunteer: recipient })
      balance-data
      (map-set volunteer-balances
        { volunteer: recipient }
        (merge balance-data 
          {
            available-tokens: (+ (get available-tokens balance-data) total-reward),
            total-earned: (+ (get total-earned balance-data) total-reward),
            last-activity: burn-block-height
          }
        )
      )
      (map-set volunteer-balances
        { volunteer: recipient }
        {
          available-tokens: total-reward,
          total-earned: total-reward,
          total-redeemed: u0,
          last-activity: burn-block-height
        }
      )
    )
    
    ;; Update global token distribution
    (var-set total-tokens-distributed (+ (var-get total-tokens-distributed) total-reward))
    
    (ok total-reward)
  )
)

;; Establish corporate partnership
(define-public (establish-corporate-partnership
  (company-name (string-ascii 100))
  (partnership-type (string-ascii 30))
  (total-commitment uint)
  (focus-areas (list 5 (string-ascii 50)))
  (duration uint)
  (impact-description (string-ascii 300))
)
  (let 
    (
      (partnership-id (var-get next-partnership-id))
      (company-representative tx-sender)
    )
    (asserts! (> total-commitment u0) ERR_INVALID_AMOUNT)
    (asserts! (> duration u0) ERR_INVALID_PARAMETERS)
    
    (map-set corporate-partnerships
      { partnership-id: partnership-id }
      {
        company-representative: company-representative,
        company-name: company-name,
        partnership-type: partnership-type,
        total-committed: total-commitment,
        total-contributed: u0,
        focus-areas: focus-areas,
        partnership-status: "ACTIVE",
        start-date: burn-block-height,
        end-date: (+ burn-block-height duration),
        impact-metrics: impact-description
      }
    )
    
    (var-set next-partnership-id (+ partnership-id u1))
    (ok partnership-id)
  )
)

;; Update impact metrics
(define-public (update-impact-metrics
  (metric-type (string-ascii 50))
  (metric-value uint)
  (measurement-unit (string-ascii 20))
  (data-source (string-ascii 100))
)
  (let 
    (
      (time-period burn-block-height)
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set impact-metrics
      { metric-type: metric-type, time-period: time-period }
      {
        metric-value: metric-value,
        measurement-unit: measurement-unit,
        data-source: data-source,
        verification-status: "VERIFIED",
        last-updated: burn-block-height
      }
    )
    (ok true)
  )
)

;; Redeem tokens (placeholder for token utility)
(define-public (redeem-tokens (amount uint) (redemption-type (string-ascii 30)))
  (let 
    (
      (volunteer tx-sender)
    )
    (match (map-get? volunteer-balances { volunteer: volunteer })
      balance-data
      (begin
        (asserts! (<= amount (get available-tokens balance-data)) ERR_INSUFFICIENT_FUNDS)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        
        (map-set volunteer-balances
          { volunteer: volunteer }
          (merge balance-data 
            {
              available-tokens: (- (get available-tokens balance-data) amount),
              total-redeemed: (+ (get total-redeemed balance-data) amount),
              last-activity: burn-block-height
            }
          )
        )
        (ok amount)
      )
      ERR_INSUFFICIENT_FUNDS
    )
  )
)

;; Read-only Functions

;; Get conservation project
(define-read-only (get-conservation-project (project-id uint))
  (map-get? conservation-projects { project-id: project-id })
)

;; Get corporate partnership
(define-read-only (get-corporate-partnership (partnership-id uint))
  (map-get? corporate-partnerships { partnership-id: partnership-id })
)

;; Get research grant
(define-read-only (get-research-grant (grant-id uint))
  (map-get? research-grants { grant-id: grant-id })
)

;; Get token reward
(define-read-only (get-token-reward (recipient principal) (activity-reference uint))
  (map-get? token-rewards { recipient: recipient, activity-reference: activity-reference })
)

;; Get volunteer token balance
(define-read-only (get-volunteer-balance (volunteer principal))
  (default-to
    { available-tokens: u0, total-earned: u0, total-redeemed: u0, last-activity: u0 }
    (map-get? volunteer-balances { volunteer: volunteer })
  )
)

;; Get project funding details
(define-read-only (get-project-funding (project-id uint) (funder principal))
  (map-get? project-funding { project-id: project-id, funder: funder })
)

;; Get impact metrics
(define-read-only (get-impact-metrics (metric-type (string-ascii 50)) (time-period uint))
  (map-get? impact-metrics { metric-type: metric-type, time-period: time-period })
)

;; Get funding pool status
(define-read-only (get-funding-status)
  {
    total-funding-pool: (var-get total-funding-pool),
    research-fund-balance: (var-get research-fund-balance),
    conservation-fund-balance: (var-get conservation-fund-balance),
    operations-fund-balance: (var-get operations-fund-balance),
    total-tokens-distributed: (var-get total-tokens-distributed)
  }
)

;; Calculate potential reward
(define-read-only (calculate-reward-preview (waste-type uint) (quantity uint))
  (calculate-token-reward waste-type quantity)
)

;; Get next IDs
(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

(define-read-only (get-next-partnership-id)
  (var-get next-partnership-id)
)

(define-read-only (get-next-grant-id)
  (var-get next-grant-id)
)

;; title: marine-conservation-funder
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

