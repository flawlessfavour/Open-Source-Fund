;; DECENTRALIZED OPEN HARDWARE INNOVATION PLATFORM (DOHIP)
;; A comprehensive DAO smart contract for managing open-source hardware projects,
;; facilitating community-driven funding decisions, and enabling collaborative
;; innovation in the hardware development ecosystem.
;;
;; Core Capabilities:
;; - Democratic governance for hardware project funding
;; - Community membership management with weighted voting
;; - Transparent proposal creation and execution
;; - Decentralized treasury management
;; - Hardware project registry and tracking
;; - Flexible voting mechanisms with customizable parameters
;; ============================================================================

;; ============================================================================
;; ERROR CONSTANTS
;; ============================================================================

(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-MEMBER-NOT-FOUND (err u101))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u102))
(define-constant ERR-VOTING-PERIOD-EXPIRED (err u103))
(define-constant ERR-VOTING-IN-PROGRESS (err u104))
(define-constant ERR-DUPLICATE-VOTE (err u105))
(define-constant ERR-INSUFFICIENT-FUNDS (err u106))
(define-constant ERR-ALREADY-EXECUTED (err u107))
(define-constant ERR-INVALID-AMOUNT (err u108))
(define-constant ERR-INVALID-DURATION (err u109))
(define-constant ERR-QUORUM-NOT-MET (err u110))
(define-constant ERR-MEMBER-EXISTS (err u111))
(define-constant ERR-INVALID-PROPOSAL-TYPE (err u112))
(define-constant ERR-PROJECT-NOT-FOUND (err u113))
(define-constant ERR-INVALID-INPUT (err u114))

;; GOVERNANCE CONSTANTS

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-VOTING-PERIOD-BLOCKS u144) ;; ~24 hours (10min blocks)
(define-constant DEFAULT-QUORUM-PERCENTAGE u51) ;; 51% participation
(define-constant DEFAULT-APPROVAL-PERCENTAGE u60) ;; 60% approval
(define-constant MAX-PERCENTAGE u100)
(define-constant MIN-PERCENTAGE u1)
(define-constant MAX-GOVERNANCE-WEIGHT u1000000)
(define-constant MAX-FUNDING-AMOUNT u100000000)

;; STATE VARIABLES

(define-data-var next-proposal-id uint u1)
(define-data-var next-project-id uint u1)
(define-data-var treasury-balance uint u0)
(define-data-var min-voting-duration uint MIN-VOTING-PERIOD-BLOCKS)
(define-data-var quorum-percentage uint DEFAULT-QUORUM-PERCENTAGE)
(define-data-var approval-percentage uint DEFAULT-APPROVAL-PERCENTAGE)

;; DATA MAPS

;; Community Members
(define-map community-members principal 
  {
    governance-weight: uint,
    registration-height: uint,
    is-active: bool,
    proposals-created: uint,
    votes-cast: uint
  })

;; Governance Proposals
(define-map governance-proposals uint
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposer: principal,
    funding-amount: uint,
    recipient: principal,
    created-at-height: uint,
    voting-ends-at-height: uint,
    votes-for: uint,
    votes-against: uint,
    is-executed: bool,
    category: (string-ascii 20),
    total-weight-voted: uint
  })

;; Vote Records
(define-map vote-records 
  {proposal-id: uint, voter: principal} 
  {
    supports: bool,
    weight: uint,
    voted-at-height: uint,
    rationale: (optional (string-ascii 200))
  })

;; Hardware Projects
(define-map hardware-projects uint
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    maintainer: principal,
    total-funding: uint,
    is-active: bool,
    created-at-height: uint,
    category: (string-ascii 50),
    milestones-completed: uint
  })

;; Funding History
(define-map funding-history 
  {project-id: uint, round: uint}
  {
    amount: uint,
    funded-at-height: uint,
    proposal-id: uint,
    milestone-description: (string-ascii 200)
  })

;; VALIDATION FUNCTIONS

(define-private (is-valid-principal (address principal))
  (and 
    (not (is-eq address 'SP000000000000000000002Q6VF78))
    (not (is-eq address 'ST000000000000000000002AMW42H))))

(define-private (is-valid-weight (weight uint))
  (and (> weight u0) (<= weight MAX-GOVERNANCE-WEIGHT)))

(define-private (is-valid-funding-amount (amount uint))
  (<= amount MAX-FUNDING-AMOUNT))

(define-private (is-valid-string (text (string-ascii 100)))
  (and (> (len text) u0) (<= (len text) u100)))

(define-private (is-valid-description (text (string-ascii 500)))
  (and (> (len text) u0) (<= (len text) u500)))

(define-private (is-valid-category (category (string-ascii 20)))
  (and (> (len category) u0) (<= (len category) u20)))

(define-private (is-valid-rationale (rationale (optional (string-ascii 200))))
  (match rationale
    text (and (> (len text) u0) (<= (len text) u200))
    true))

(define-private (is-valid-proposal-category (category (string-ascii 20)))
  (or 
    (is-eq category "hardware-funding") 
    (is-eq category "governance-change") 
    (is-eq category "membership-update")))

;; READ-ONLY FUNCTIONS - Member Information

(define-read-only (get-member-info (member principal))
  (map-get? community-members member))

(define-read-only (is-active-member (member principal))
  (match (map-get? community-members member)
    member-data (get is-active member-data)
    false))

(define-read-only (get-member-weight (member principal))
  (match (map-get? community-members member)
    member-data (get governance-weight member-data)
    u0))

;; READ-ONLY FUNCTIONS - Proposal Information

(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? governance-proposals proposal-id))

(define-read-only (get-vote-record (proposal-id uint) (voter principal))
  (map-get? vote-records {proposal-id: proposal-id, voter: voter}))

(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? vote-records {proposal-id: proposal-id, voter: voter})))

(define-read-only (get-total-votes (proposal-id uint))
  (match (map-get? governance-proposals proposal-id)
    proposal (+ (get votes-for proposal) (get votes-against proposal))
    u0))

(define-read-only (is-proposal-successful (proposal-id uint))
  (match (map-get? governance-proposals proposal-id)
    proposal 
      (let (
        (total-weight (get total-weight-voted proposal))
        (votes-for (get votes-for proposal))
        (approval-rate (if (> total-weight u0) 
                         (* (/ votes-for total-weight) MAX-PERCENTAGE) 
                         u0))
        (quorum-met (>= total-weight (var-get quorum-percentage)))
        (approval-met (>= approval-rate (var-get approval-percentage)))
      )
      (and quorum-met approval-met))
    false))

(define-read-only (has-voting-ended (proposal-id uint))
  (match (map-get? governance-proposals proposal-id)
    proposal (>= stacks-block-height (get voting-ends-at-height proposal))
    true))

;; READ-ONLY FUNCTIONS - System Information

(define-read-only (get-treasury-balance)
  (var-get treasury-balance))

(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id))

(define-read-only (get-governance-parameters)
  {
    min-voting-duration: (var-get min-voting-duration),
    quorum-threshold: (var-get quorum-percentage),
    approval-threshold: (var-get approval-percentage)
  })

;; READ-ONLY FUNCTIONS - Project Information

(define-read-only (get-project-info (project-id uint))
  (map-get? hardware-projects project-id))

(define-read-only (get-funding-info (project-id uint) (round uint))
  (map-get? funding-history {project-id: project-id, round: round}))

;; PRIVATE UTILITY FUNCTIONS

(define-private (calculate-vote-distribution (weight uint) (supports bool))
  (if supports
    {for-increase: weight, against-increase: u0}
    {for-increase: u0, against-increase: weight}))

;; PUBLIC FUNCTIONS - Membership Management

(define-public (register-member (initial-weight uint))
  (let (
    (existing-member (get-member-info tx-sender))
  )
  (asserts! (is-valid-weight initial-weight) ERR-INVALID-AMOUNT)
  (asserts! (is-none existing-member) ERR-MEMBER-EXISTS)
  
  (ok (map-set community-members tx-sender
    {
      governance-weight: initial-weight,
      registration-height: stacks-block-height,
      is-active: true,
      proposals-created: u0,
      votes-cast: u0
    }))))

(define-public (update-member-weight (member principal) (new-weight uint))
  (let (
    (member-info (unwrap! (get-member-info member) ERR-MEMBER-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
  (asserts! (is-valid-principal member) ERR-INVALID-INPUT)
  (asserts! (is-valid-weight new-weight) ERR-INVALID-AMOUNT)
  
  (map-set community-members member
    (merge member-info {governance-weight: new-weight}))
  (ok true)))

(define-public (deactivate-member (member principal))
  (let (
    (member-info (unwrap! (get-member-info member) ERR-MEMBER-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
  (asserts! (is-valid-principal member) ERR-INVALID-INPUT)
  
  (map-set community-members member
    (merge member-info {is-active: false}))
  (ok true)))

;; PUBLIC FUNCTIONS - Proposal Creation

(define-public (create-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500)) 
  (funding-amount uint)
  (recipient principal)
  (voting-duration uint)
  (category (string-ascii 20)))
  (let (
    (proposal-id (var-get next-proposal-id))
    (member-info (unwrap! (get-member-info tx-sender) ERR-MEMBER-NOT-FOUND))
  )
  (asserts! (get is-active member-info) ERR-MEMBER-NOT-FOUND)
  (asserts! (is-valid-string title) ERR-INVALID-INPUT)
  (asserts! (is-valid-description description) ERR-INVALID-INPUT)
  (asserts! (is-valid-funding-amount funding-amount) ERR-INVALID-AMOUNT)
  (asserts! (is-valid-principal recipient) ERR-INVALID-INPUT)
  (asserts! (is-valid-category category) ERR-INVALID-INPUT)
  (asserts! (>= voting-duration (var-get min-voting-duration)) ERR-INVALID-DURATION)
  (asserts! (is-valid-proposal-category category) ERR-INVALID-PROPOSAL-TYPE)
  
  (map-set governance-proposals proposal-id
    {
      title: title,
      description: description,
      proposer: tx-sender,
      funding-amount: funding-amount,
      recipient: recipient,
      created-at-height: stacks-block-height,
      voting-ends-at-height: (+ stacks-block-height voting-duration),
      votes-for: u0,
      votes-against: u0,
      is-executed: false,
      category: category,
      total-weight-voted: u0
    })
  
  (map-set community-members tx-sender
    (merge member-info 
      {proposals-created: (+ (get proposals-created member-info) u1)}))
  
  (var-set next-proposal-id (+ proposal-id u1))
  (ok proposal-id)))

;; PUBLIC FUNCTIONS - Voting

(define-public (cast-vote 
  (proposal-id uint) 
  (supports bool) 
  (rationale (optional (string-ascii 200))))
  (let (
    (proposal (unwrap! (get-proposal-info proposal-id) ERR-PROPOSAL-NOT-FOUND))
    (member-info (unwrap! (get-member-info tx-sender) ERR-MEMBER-NOT-FOUND))
    (member-weight (get governance-weight member-info))
    (existing-vote (get-vote-record proposal-id tx-sender))
    (vote-impact (calculate-vote-distribution member-weight supports))
  )
  (asserts! (get is-active member-info) ERR-MEMBER-NOT-FOUND)
  (asserts! (not (has-voting-ended proposal-id)) ERR-VOTING-PERIOD-EXPIRED)
  (asserts! (is-none existing-vote) ERR-DUPLICATE-VOTE)
  (asserts! (is-valid-rationale rationale) ERR-INVALID-INPUT)
  
  ;; Record vote
  (map-set vote-records {proposal-id: proposal-id, voter: tx-sender}
    {
      supports: supports,
      weight: member-weight,
      voted-at-height: stacks-block-height,
      rationale: rationale
    })
  
  ;; Update proposal vote tallies
  (map-set governance-proposals proposal-id
    (merge proposal
      {
        votes-for: (+ (get votes-for proposal) (get for-increase vote-impact)),
        votes-against: (+ (get votes-against proposal) (get against-increase vote-impact)),
        total-weight-voted: (+ (get total-weight-voted proposal) member-weight)
      }))
  
  ;; Update member statistics
  (map-set community-members tx-sender
    (merge member-info 
      {votes-cast: (+ (get votes-cast member-info) u1)}))
  
  (ok true)))

;; PUBLIC FUNCTIONS - Proposal Execution

(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (get-proposal-info proposal-id) ERR-PROPOSAL-NOT-FOUND))
  )
  (asserts! (has-voting-ended proposal-id) ERR-VOTING-IN-PROGRESS)
  (asserts! (not (get is-executed proposal)) ERR-ALREADY-EXECUTED)
  (asserts! (is-proposal-successful proposal-id) ERR-QUORUM-NOT-MET)
  
  ;; Mark as executed
  (map-set governance-proposals proposal-id
    (merge proposal {is-executed: true}))
  
  ;; Execute based on category
  (if (is-eq (get category proposal) "hardware-funding")
    (distribute-funding 
      (get funding-amount proposal) 
      (get recipient proposal)
      proposal-id)
    (ok true))))

(define-private (distribute-funding 
  (amount uint) 
  (recipient principal) 
  (proposal-id uint))
  (let (
    (current-balance (var-get treasury-balance))
  )
  (asserts! (>= current-balance amount) ERR-INSUFFICIENT-FUNDS)
  (var-set treasury-balance (- current-balance amount))
  ;; In production: integrate actual token transfer
  (ok true)))

;; ============================================================================
;; PUBLIC FUNCTIONS - Treasury Management
;; ============================================================================

(define-public (contribute-to-treasury (amount uint))
  (begin
    (asserts! (is-valid-funding-amount amount) ERR-INVALID-AMOUNT)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (ok true)))

;; ============================================================================
;; PUBLIC FUNCTIONS - Project Management
;; ============================================================================

(define-public (register-project 
  (name (string-ascii 100))
  (description (string-ascii 500))
  (category (string-ascii 50)))
  (let (
    (project-id (var-get next-project-id))
    (member-info (unwrap! (get-member-info tx-sender) ERR-MEMBER-NOT-FOUND))
  )
  (asserts! (get is-active member-info) ERR-MEMBER-NOT-FOUND)
  (asserts! (is-valid-string name) ERR-INVALID-INPUT)
  (asserts! (is-valid-description description) ERR-INVALID-INPUT)
  (asserts! (and (> (len category) u0) (<= (len category) u50)) ERR-INVALID-INPUT)
  
  (map-set hardware-projects project-id
    {
      name: name,
      description: description,
      maintainer: tx-sender,
      total-funding: u0,
      is-active: true,
      created-at-height: stacks-block-height,
      category: category,
      milestones-completed: u0
    })
  
  (var-set next-project-id (+ project-id u1))
  (ok project-id)))

(define-public (complete-milestone 
  (project-id uint) 
  (milestone-description (string-ascii 200)))
  (let (
    (project (unwrap! (get-project-info project-id) ERR-PROJECT-NOT-FOUND))
  )
  (asserts! (and (> (len milestone-description) u0) 
                 (<= (len milestone-description) u200)) ERR-INVALID-INPUT)
  (asserts! (is-eq tx-sender (get maintainer project)) ERR-UNAUTHORIZED)
  
  (map-set hardware-projects project-id
    (merge project 
      {milestones-completed: (+ (get milestones-completed project) u1)}))
  (ok true)))

;; ============================================================================
;; PUBLIC FUNCTIONS - Governance Parameters
;; ============================================================================

(define-public (update-quorum-requirement (new-quorum uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (and (>= new-quorum MIN-PERCENTAGE) 
                   (<= new-quorum MAX-PERCENTAGE)) ERR-INVALID-AMOUNT)
    (var-set quorum-percentage new-quorum)
    (ok true)))

(define-public (update-approval-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (and (>= new-threshold MIN-PERCENTAGE) 
                   (<= new-threshold MAX-PERCENTAGE)) ERR-INVALID-AMOUNT)
    (var-set approval-percentage new-threshold)
    (ok true)))

(define-public (update-min-voting-duration (new-duration uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (>= new-duration MIN-PERCENTAGE) ERR-INVALID-AMOUNT)
    (var-set min-voting-duration new-duration)
    (ok true)))