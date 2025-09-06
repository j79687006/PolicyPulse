;; Policy Coalition System for PolicyPulse
;; Enables organized community advocacy and coordinated policy influence

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u500))
(define-constant err-not-found (err u501))
(define-constant err-invalid-input (err u502))
(define-constant err-coalition-exists (err u503))
(define-constant err-already-member (err u504))
(define-constant err-not-member (err u505))
(define-constant err-insufficient-funds (err u506))
(define-constant err-coalition-inactive (err u507))
(define-constant err-campaign-exists (err u508))
(define-constant err-invalid-membership-type (err u509))

;; Coalition configuration constants
(define-constant min-coalition-stake u5000000)    ;; 5 STX minimum to create coalition
(define-constant min-member-contribution u1000000) ;; 1 STX minimum member contribution  
(define-constant max-coalition-members u100)       ;; Maximum members per coalition
(define-constant campaign-duration-blocks u20160) ;; ~2 weeks default campaign duration
(define-constant voting-weight-multiplier u2)     ;; 2x voting weight for coalition members

;; Data variables
(define-data-var next-coalition-id uint u1)
(define-data-var next-campaign-id uint u1)
(define-data-var total-coalitions uint u0)
(define-data-var total-coalition-funds uint u0)

;; Coalition data structures
(define-map coalitions
  { coalition-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    founder: principal,
    focus-areas: (list 5 (string-ascii 30)),
    member-count: uint,
    total-pooled-funds: uint,
    voting-power: uint,
    active: bool,
    created-at: uint,
    governance-type: (string-ascii 20)
  }
)

;; Coalition membership tracking
(define-map coalition-members
  { coalition-id: uint, member: principal }
  {
    joined-at: uint,
    contribution-amount: uint,
    membership-type: (string-ascii 20), ;; "founder", "regular", "supporter"
    voting-weight: uint,
    campaigns-participated: uint
  }
)

;; Coalition advocacy campaigns
(define-map advocacy-campaigns
  { campaign-id: uint }
  {
    coalition-id: uint,
    policy-id: uint,
    campaign-name: (string-ascii 100),
    campaign-goal: (string-ascii 300),
    target-support-level: uint,
    current-support: uint,
    resources-allocated: uint,
    start-block: uint,
    end-block: uint,
    status: (string-ascii 20),
    success-metrics: uint
  }
)

;; Member lists for each coalition
(define-map coalition-member-lists
  { coalition-id: uint }
  { members: (list 100 principal) }
)

;; Campaign participation tracking
(define-map campaign-participants
  { campaign-id: uint, participant: principal }
  {
    contribution-amount: uint,
    advocacy-actions: uint,
    participation-score: uint
  }
)

;; Coalition voting coordination
(define-map coordinated-votes
  { coalition-id: uint, policy-id: uint }
  {
    coalition-stance: (string-ascii 10), ;; "support", "oppose", "neutral"
    coordinator: principal,
    member-alignment: uint,
    total-coalition-votes: uint,
    voting-start: uint
  }
)

;; Helper functions
(define-private (calculate-voting-weight (member-type (string-ascii 20)) (contribution uint))
  (let (
    (base-weight (if (is-eq member-type "founder") u3
      (if (is-eq member-type "regular") u2 u1)))
    (contribution-bonus (/ contribution u1000000))
  )
    (+ base-weight contribution-bonus)
  )
)

(define-private (validate-membership-type (member-type (string-ascii 20)))
  (or 
    (is-eq member-type "founder")
    (is-eq member-type "regular")
    (is-eq member-type "supporter")
  )
)

;; Read-only functions
(define-read-only (get-coalition (coalition-id uint))
  (map-get? coalitions { coalition-id: coalition-id })
)

(define-read-only (get-coalition-member (coalition-id uint) (member principal))
  (map-get? coalition-members { coalition-id: coalition-id, member: member })
)

(define-read-only (get-advocacy-campaign (campaign-id uint))
  (map-get? advocacy-campaigns { campaign-id: campaign-id })
)

(define-read-only (get-coalition-members (coalition-id uint))
  (default-to { members: (list) } (map-get? coalition-member-lists { coalition-id: coalition-id }))
)

(define-read-only (get-coalition-stance (coalition-id uint) (policy-id uint))
  (map-get? coordinated-votes { coalition-id: coalition-id, policy-id: policy-id })
)

(define-read-only (is-coalition-member (coalition-id uint) (user principal))
  (is-some (get-coalition-member coalition-id user))
)

;; Public functions
(define-public (create-coalition
  (name (string-ascii 50))
  (description (string-ascii 200))
  (focus-areas (list 5 (string-ascii 30)))
  (governance-type (string-ascii 20))
  (initial-stake uint))
  (let (
    (coalition-id (var-get next-coalition-id))
  )
    ;; Validate inputs
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len description) u0) err-invalid-input)
    (asserts! (>= initial-stake min-coalition-stake) err-insufficient-funds)
    (asserts! (>= (stx-get-balance tx-sender) initial-stake) err-insufficient-funds)
    
    ;; Transfer initial stake
    (try! (stx-transfer? initial-stake tx-sender (as-contract tx-sender)))
    
    ;; Create coalition
    (map-set coalitions
      { coalition-id: coalition-id }
      {
        name: name,
        description: description,
        founder: tx-sender,
        focus-areas: focus-areas,
        member-count: u1,
        total-pooled-funds: initial-stake,
        voting-power: (calculate-voting-weight "founder" initial-stake),
        active: true,
        created-at: stacks-block-height,
        governance-type: governance-type
      }
    )
    
    ;; Add founder as first member
    (map-set coalition-members
      { coalition-id: coalition-id, member: tx-sender }
      {
        joined-at: stacks-block-height,
        contribution-amount: initial-stake,
        membership-type: "founder",
        voting-weight: (calculate-voting-weight "founder" initial-stake),
        campaigns-participated: u0
      }
    )
    
    ;; Initialize member list
    (map-set coalition-member-lists
      { coalition-id: coalition-id }
      { members: (list tx-sender) }
    )
    
    ;; Update system totals
    (var-set next-coalition-id (+ coalition-id u1))
    (var-set total-coalitions (+ (var-get total-coalitions) u1))
    (var-set total-coalition-funds (+ (var-get total-coalition-funds) initial-stake))
    
    (ok coalition-id)
  )
)

(define-public (join-coalition
  (coalition-id uint)
  (contribution uint)
  (membership-type (string-ascii 20)))
  (let (
    (coalition (unwrap! (get-coalition coalition-id) err-not-found))
    (current-members (get-coalition-members coalition-id))
    (voting-weight (calculate-voting-weight membership-type contribution))
  )
    ;; Validate membership request
    (asserts! (get active coalition) err-coalition-inactive)
    (asserts! (< (get member-count coalition) max-coalition-members) err-invalid-input)
    (asserts! (is-none (get-coalition-member coalition-id tx-sender)) err-already-member)
    (asserts! (validate-membership-type membership-type) err-invalid-membership-type)
    (asserts! (>= contribution min-member-contribution) err-insufficient-funds)
    (asserts! (>= (stx-get-balance tx-sender) contribution) err-insufficient-funds)
    
    ;; Transfer contribution
    (try! (stx-transfer? contribution tx-sender (as-contract tx-sender)))
    
    ;; Add member
    (map-set coalition-members
      { coalition-id: coalition-id, member: tx-sender }
      {
        joined-at: stacks-block-height,
        contribution-amount: contribution,
        membership-type: membership-type,
        voting-weight: voting-weight,
        campaigns-participated: u0
      }
    )
    
    ;; Update coalition stats
    (map-set coalitions
      { coalition-id: coalition-id }
      (merge coalition {
        member-count: (+ (get member-count coalition) u1),
        total-pooled-funds: (+ (get total-pooled-funds coalition) contribution),
        voting-power: (+ (get voting-power coalition) voting-weight)
      })
    )
    
    ;; Update member list
    (map-set coalition-member-lists
      { coalition-id: coalition-id }
      { members: (unwrap-panic (as-max-len? (append (get members current-members) tx-sender) u100)) }
    )
    
    (var-set total-coalition-funds (+ (var-get total-coalition-funds) contribution))
    (ok true)
  )
)

(define-public (create-advocacy-campaign
  (coalition-id uint)
  (policy-id uint)
  (campaign-name (string-ascii 100))
  (campaign-goal (string-ascii 300))
  (resources-to-allocate uint)
  (target-support uint))
  (let (
    (coalition (unwrap! (get-coalition coalition-id) err-not-found))
    (member-info (unwrap! (get-coalition-member coalition-id tx-sender) err-not-member))
    (campaign-id (var-get next-campaign-id))
  )
    ;; Validate campaign creation
    (asserts! (get active coalition) err-coalition-inactive)
    (asserts! (or 
      (is-eq (get membership-type member-info) "founder")
      (is-eq (get membership-type member-info) "regular")
    ) err-unauthorized)
    (asserts! (<= resources-to-allocate (get total-pooled-funds coalition)) err-insufficient-funds)
    (asserts! (> target-support u0) err-invalid-input)
    
    ;; Create advocacy campaign
    (map-set advocacy-campaigns
      { campaign-id: campaign-id }
      {
        coalition-id: coalition-id,
        policy-id: policy-id,
        campaign-name: campaign-name,
        campaign-goal: campaign-goal,
        target-support-level: target-support,
        current-support: u0,
        resources-allocated: resources-to-allocate,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height campaign-duration-blocks),
        status: "active",
        success-metrics: u0
      }
    )
    
    ;; Update coalition funds
    (map-set coalitions
      { coalition-id: coalition-id }
      (merge coalition {
        total-pooled-funds: (- (get total-pooled-funds coalition) resources-to-allocate)
      })
    )
    
    (var-set next-campaign-id (+ campaign-id u1))
    (ok campaign-id)
  )
)

(define-public (coordinate-coalition-vote
  (coalition-id uint)
  (policy-id uint)
  (stance (string-ascii 10)))
  (let (
    (coalition (unwrap! (get-coalition coalition-id) err-not-found))
    (member-info (unwrap! (get-coalition-member coalition-id tx-sender) err-not-member))
  )
    ;; Only founders can coordinate votes
    (asserts! (is-eq (get membership-type member-info) "founder") err-unauthorized)
    (asserts! (get active coalition) err-coalition-inactive)
    (asserts! (or (is-eq stance "support") (is-eq stance "oppose") (is-eq stance "neutral")) err-invalid-input)
    
    ;; Record coalition stance
    (map-set coordinated-votes
      { coalition-id: coalition-id, policy-id: policy-id }
      {
        coalition-stance: stance,
        coordinator: tx-sender,
        member-alignment: u0,
        total-coalition-votes: u0,
        voting-start: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (participate-in-campaign
  (campaign-id uint)
  (action-type (string-ascii 20))
  (contribution uint))
  (let (
    (campaign (unwrap! (get-advocacy-campaign campaign-id) err-not-found))
    (coalition (unwrap! (get-coalition (get coalition-id campaign)) err-not-found))
    (member-info (unwrap! (get-coalition-member (get coalition-id campaign) tx-sender) err-not-member))
    (current-participation (default-to
      { contribution-amount: u0, advocacy-actions: u0, participation-score: u0 }
      (map-get? campaign-participants { campaign-id: campaign-id, participant: tx-sender })
    ))
  )
    ;; Validate participation
    (asserts! (is-eq (get status campaign) "active") err-coalition-inactive)
    (asserts! (< stacks-block-height (get end-block campaign)) err-coalition-inactive)
    (asserts! (>= (stx-get-balance tx-sender) contribution) err-insufficient-funds)
    
    ;; Process contribution if provided
    (if (> contribution u0)
      (try! (stx-transfer? contribution tx-sender (as-contract tx-sender)))
      true
    )
    
    ;; Update participation tracking
    (map-set campaign-participants
      { campaign-id: campaign-id, participant: tx-sender }
      {
        contribution-amount: (+ (get contribution-amount current-participation) contribution),
        advocacy-actions: (+ (get advocacy-actions current-participation) u1),
        participation-score: (+ (get participation-score current-participation) u10)
      }
    )
    
    ;; Update member campaign participation count
    (map-set coalition-members
      { coalition-id: (get coalition-id campaign), member: tx-sender }
      (merge member-info {
        campaigns-participated: (+ (get campaigns-participated member-info) u1)
      })
    )
    
    ;; Update campaign progress
    (map-set advocacy-campaigns
      { campaign-id: campaign-id }
      (merge campaign {
        current-support: (+ (get current-support campaign) u1),
        success-metrics: (+ (get success-metrics campaign) (get participation-score current-participation))
      })
    )
    
    (ok true)
  )
)

(define-public (allocate-coalition-resources
  (coalition-id uint)
  (recipient principal)
  (amount uint)
  (purpose (string-ascii 100)))
  (let (
    (coalition (unwrap! (get-coalition coalition-id) err-not-found))
    (member-info (unwrap! (get-coalition-member coalition-id tx-sender) err-not-member))
  )
    ;; Only founder can allocate resources
    (asserts! (is-eq (get membership-type member-info) "founder") err-unauthorized)
    (asserts! (get active coalition) err-coalition-inactive)
    (asserts! (<= amount (get total-pooled-funds coalition)) err-insufficient-funds)
    (asserts! (> amount u0) err-invalid-input)
    
    ;; Transfer resources
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    
    ;; Update coalition funds
    (map-set coalitions
      { coalition-id: coalition-id }
      (merge coalition {
        total-pooled-funds: (- (get total-pooled-funds coalition) amount)
      })
    )
    
    (var-set total-coalition-funds (- (var-get total-coalition-funds) amount))
    (ok amount)
  )
)

(define-public (leave-coalition (coalition-id uint))
  (let (
    (coalition (unwrap! (get-coalition coalition-id) err-not-found))
    (member-info (unwrap! (get-coalition-member coalition-id tx-sender) err-not-member))
    (current-members (get-coalition-members coalition-id))
    (refund-amount (/ (get contribution-amount member-info) u2)) ;; 50% refund when leaving
  )
    ;; Founder cannot leave (transfer ownership first)
    (asserts! (not (is-eq (get membership-type member-info) "founder")) err-unauthorized)
    
    ;; Process refund if coalition has sufficient funds
    (if (and (> refund-amount u0) (>= (get total-pooled-funds coalition) refund-amount))
      (begin
        (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
        (map-set coalitions
          { coalition-id: coalition-id }
          (merge coalition {
            total-pooled-funds: (- (get total-pooled-funds coalition) refund-amount),
            member-count: (- (get member-count coalition) u1),
            voting-power: (- (get voting-power coalition) (get voting-weight member-info))
          })
        )
      )
      true
    )
    
    ;; Remove member
    (map-delete coalition-members { coalition-id: coalition-id, member: tx-sender })
    
    (ok refund-amount)
  )
)

(define-public (dissolve-coalition (coalition-id uint))
  (let (
    (coalition (unwrap! (get-coalition coalition-id) err-not-found))
    (member-info (unwrap! (get-coalition-member coalition-id tx-sender) err-not-member))
  )
    ;; Only founder can dissolve
    (asserts! (is-eq (get membership-type member-info) "founder") err-unauthorized)
    
    ;; Deactivate coalition
    (map-set coalitions
      { coalition-id: coalition-id }
      (merge coalition { active: false })
    )
    
    ;; Refund remaining funds to founder
    (let ((remaining-funds (get total-pooled-funds coalition)))
      (if (> remaining-funds u0)
        (try! (as-contract (stx-transfer? remaining-funds tx-sender tx-sender)))
        true
      )
    )
    
    (ok true)
  )
)

;; Analytics and reporting functions
(define-read-only (get-coalition-effectiveness (coalition-id uint))
  (let (
    (coalition (get-coalition coalition-id))
    (total-campaigns (var-get next-campaign-id))
  )
    (match coalition
      coalition-data {
        coalition-id: coalition-id,
        member-count: (get member-count coalition-data),
        voting-power: (get voting-power coalition-data),
        resource-efficiency: (if (> (get total-pooled-funds coalition-data) u0)
          (/ (get voting-power coalition-data) (get total-pooled-funds coalition-data))
          u0
        ),
        active-status: (get active coalition-data)
      }
      { coalition-id: coalition-id, member-count: u0, voting-power: u0, resource-efficiency: u0, active-status: false }
    )
  )
)

(define-read-only (get-coalition-dashboard)
  {
    total-coalitions: (var-get total-coalitions),
    total-pooled-funds: (var-get total-coalition-funds),
    active-campaigns: (- (var-get next-campaign-id) u1),
    min-stake: min-coalition-stake,
    max-members: max-coalition-members
  }
)

(define-read-only (get-member-influence-score (coalition-id uint) (member principal))
  (match (get-coalition-member coalition-id member)
    member-info {
      member: member,
      voting-weight: (get voting-weight member-info),
      contribution-ratio: (/ (* (get contribution-amount member-info) u100) 
        (get total-pooled-funds (unwrap-panic (get-coalition coalition-id)))),
      campaigns-participated: (get campaigns-participated member-info),
      membership-duration: (- stacks-block-height (get joined-at member-info))
    }
    { member: member, voting-weight: u0, contribution-ratio: u0, campaigns-participated: u0, membership-duration: u0 }
  )
)

(define-read-only (get-campaign-performance (campaign-id uint))
  (match (get-advocacy-campaign campaign-id)
    campaign-data {
      campaign-id: campaign-id,
      support-ratio: (/ (* (get current-support campaign-data) u100) (get target-support-level campaign-data)),
      resource-utilization: (get resources-allocated campaign-data),
      time-remaining: (if (> (get end-block campaign-data) stacks-block-height)
        (- (get end-block campaign-data) stacks-block-height)
        u0
      ),
      success-score: (get success-metrics campaign-data)
    }
    { campaign-id: campaign-id, support-ratio: u0, resource-utilization: u0, time-remaining: u0, success-score: u0 }
  )
)

;; Administrative functions
(define-public (update-coalition-settings
  (coalition-id uint)
  (new-description (string-ascii 200))
  (new-focus-areas (list 5 (string-ascii 30))))
  (let (
    (coalition (unwrap! (get-coalition coalition-id) err-not-found))
    (member-info (unwrap! (get-coalition-member coalition-id tx-sender) err-not-member))
  )
    (asserts! (is-eq (get membership-type member-info) "founder") err-unauthorized)
    (asserts! (> (len new-description) u0) err-invalid-input)
    
    (map-set coalitions
      { coalition-id: coalition-id }
      (merge coalition {
        description: new-description,
        focus-areas: new-focus-areas
      })
    )
    (ok true)
  )
)
