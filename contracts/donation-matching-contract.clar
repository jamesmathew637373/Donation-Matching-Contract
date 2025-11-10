(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-campaign-ended (err u104))
(define-constant err-campaign-not-ended (err u105))
(define-constant err-already-withdrawn (err u106))
(define-constant err-no-donations (err u107))
(define-constant err-milestone-not-found (err u108))
(define-constant err-milestone-already-completed (err u109))
(define-constant err-milestone-not-reached (err u110))
(define-constant err-refund-not-found (err u111))
(define-constant err-refund-already-processed (err u112))
(define-constant err-refund-not-allowed (err u113))
(define-constant err-update-not-found (err u114))
(define-constant err-empty-update (err u115))
(define-constant err-tier-not-found (err u116))
(define-constant err-tier-exists (err u117))
(define-constant err-invalid-tier (err u118))

(define-map campaigns
  { campaign-id: uint }
  {
    creator: principal,
    beneficiary: principal,
    matcher: principal,
    goal: uint,
    match-ratio: uint,
    match-cap: uint,
    end-block: uint,
    total-donations: uint,
    total-matched: uint,
    withdrawn: bool,
    active: bool
  }
)

(define-map donations
  { campaign-id: uint, donor: principal }
  { amount: uint, matched-amount: uint, stacks-block-height: uint }
)

(define-map campaign-donors
  { campaign-id: uint }
  { donor-list: (list 100 principal) }
)

(define-map campaign-milestones
  { campaign-id: uint, milestone-id: uint }
  {
    description: (string-ascii 100),
    target-amount: uint,
    completed: bool,
    completion-block: uint,
    withdrawn: bool
  }
)

(define-map campaign-milestone-count
  { campaign-id: uint }
  { count: uint }
)

(define-map refund-requests
  { campaign-id: uint, donor: principal }
  {
    amount: uint,
    matched-amount: uint,
    request-block: uint,
    reason: (string-ascii 100),
    approved: bool,
    processed: bool
  }
)

(define-map campaign-updates
  { campaign-id: uint, update-id: uint }
  {
    title: (string-ascii 100),
    content: (string-ascii 500),
    creator: principal,
    block-height: uint,
    update-type: (string-ascii 20)
  }
)

(define-map campaign-update-count
  { campaign-id: uint }
  { count: uint }
)

(define-map reward-tiers
  { campaign-id: uint, tier-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    min-amount: uint,
    max-backers: uint,
    current-backers: uint
  }
)

(define-map campaign-tier-count
  { campaign-id: uint }
  { count: uint }
)

(define-map donor-rewards
  { campaign-id: uint, donor: principal }
  { tier-id: uint, claimed: bool }
)

(define-data-var next-campaign-id uint u1)

(define-public (create-campaign 
  (beneficiary principal)
  (matcher principal)
  (goal uint)
  (match-ratio uint)
  (match-cap uint)
  (duration uint))
  (let
    (
      (campaign-id (var-get next-campaign-id))
      (end-block (+ stacks-block-height duration))
    )
    (asserts! (> goal u0) err-invalid-amount)
    (asserts! (> match-ratio u0) err-invalid-amount)
    (asserts! (<= match-ratio u200) err-invalid-amount)
    (asserts! (> match-cap u0) err-invalid-amount)
    (asserts! (> duration u0) err-invalid-amount)
    
    (map-set campaigns
      { campaign-id: campaign-id }
      {
        creator: tx-sender,
        beneficiary: beneficiary,
        matcher: matcher,
        goal: goal,
        match-ratio: match-ratio,
        match-cap: match-cap,
        end-block: end-block,
        total-donations: u0,
        total-matched: u0,
        withdrawn: false,
        active: true
      }
    )
    
    (map-set campaign-donors
      { campaign-id: campaign-id }
      { donor-list: (list) }
    )
    
    (map-set campaign-milestone-count
      { campaign-id: campaign-id }
      { count: u0 }
    )
    
    (map-set campaign-update-count
      { campaign-id: campaign-id }
      { count: u0 }
    )
    
    (map-set campaign-tier-count
      { campaign-id: campaign-id }
      { count: u0 }
    )
    
    (var-set next-campaign-id (+ campaign-id u1))
    (ok campaign-id)
  )
)

(define-public (donate (campaign-id uint) (amount uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (existing-donation (map-get? donations { campaign-id: campaign-id, donor: tx-sender }))
      (computed-match (/ (* amount (get match-ratio campaign)) u100))
      (remaining-match (if (> (get match-cap campaign) (get total-matched campaign)) (- (get match-cap campaign) (get total-matched campaign)) u0))
      (actual-match-amount (if (> computed-match remaining-match) remaining-match computed-match))
      (donors (default-to { donor-list: (list) } (map-get? campaign-donors { campaign-id: campaign-id })))
    )
    (asserts! (get active campaign) err-campaign-ended)
    (asserts! (< stacks-block-height (get end-block campaign)) err-campaign-ended)
    (asserts! (> amount u0) err-invalid-amount)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (match existing-donation
      some-donation
        (map-set donations
          { campaign-id: campaign-id, donor: tx-sender }
          {
            amount: (+ (get amount some-donation) amount),
            matched-amount: (+ (get matched-amount some-donation) actual-match-amount),
            stacks-block-height: stacks-block-height
          }
        )
      (begin
        (map-set donations
          { campaign-id: campaign-id, donor: tx-sender }
          {
            amount: amount,
            matched-amount: actual-match-amount,
            stacks-block-height: stacks-block-height
          }
        )
        (map-set campaign-donors
          { campaign-id: campaign-id }
          { donor-list: (unwrap! (as-max-len? (append (get donor-list donors) tx-sender) u100) err-invalid-amount) }
        )
      )
    )
    
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign {
        total-donations: (+ (get total-donations campaign) amount),
        total-matched: (+ (get total-matched campaign) actual-match-amount)
      })
    )
    
    (ok { donated: amount, matched: actual-match-amount })
  )
)

(define-public (fund-matching (campaign-id uint) (amount uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get matcher campaign)) err-owner-only)
    (asserts! (> amount u0) err-invalid-amount)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (ok amount)
  )
)

(define-public (withdraw-funds (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (total-amount (+ (get total-donations campaign) (get total-matched campaign)))
    )
    (asserts! (is-eq tx-sender (get beneficiary campaign)) err-owner-only)
    (asserts! (>= stacks-block-height (get end-block campaign)) err-campaign-not-ended)
    (asserts! (not (get withdrawn campaign)) err-already-withdrawn)
    (asserts! (> total-amount u0) err-no-donations)
    
    (try! (as-contract (stx-transfer? total-amount tx-sender (get beneficiary campaign))))
    
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { withdrawn: true, active: false })
    )
    
    (ok total-amount)
  )
)

(define-public (end-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-owner-only)
    (asserts! (get active campaign) err-campaign-ended)
    
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { active: false })
    )
    
    (ok true)
  )
)

(define-public (create-milestone (campaign-id uint) (description (string-ascii 100)) (target-amount uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (milestone-count-data (default-to { count: u0 } (map-get? campaign-milestone-count { campaign-id: campaign-id })))
      (milestone-id (get count milestone-count-data))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-owner-only)
    (asserts! (get active campaign) err-campaign-ended)
    (asserts! (> target-amount u0) err-invalid-amount)
    (asserts! (<= target-amount (get goal campaign)) err-invalid-amount)
    
    (map-set campaign-milestones
      { campaign-id: campaign-id, milestone-id: milestone-id }
      {
        description: description,
        target-amount: target-amount,
        completed: false,
        completion-block: u0,
        withdrawn: false
      }
    )
    
    (map-set campaign-milestone-count
      { campaign-id: campaign-id }
      { count: (+ milestone-id u1) }
    )
    
    (ok milestone-id)
  )
)

(define-public (complete-milestone (campaign-id uint) (milestone-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (milestone (unwrap! (map-get? campaign-milestones { campaign-id: campaign-id, milestone-id: milestone-id }) err-milestone-not-found))
      (total-raised (+ (get total-donations campaign) (get total-matched campaign)))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-owner-only)
    (asserts! (not (get completed milestone)) err-milestone-already-completed)
    (asserts! (>= total-raised (get target-amount milestone)) err-milestone-not-reached)
    
    (map-set campaign-milestones
      { campaign-id: campaign-id, milestone-id: milestone-id }
      (merge milestone { completed: true, completion-block: stacks-block-height })
    )
    
    (ok true)
  )
)

(define-public (withdraw-milestone-funds (campaign-id uint) (milestone-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (milestone (unwrap! (map-get? campaign-milestones { campaign-id: campaign-id, milestone-id: milestone-id }) err-milestone-not-found))
    )
    (asserts! (is-eq tx-sender (get beneficiary campaign)) err-owner-only)
    (asserts! (get completed milestone) err-milestone-not-reached)
    (asserts! (not (get withdrawn milestone)) err-already-withdrawn)
    
    (try! (as-contract (stx-transfer? (get target-amount milestone) tx-sender (get beneficiary campaign))))
    
    (map-set campaign-milestones
      { campaign-id: campaign-id, milestone-id: milestone-id }
      (merge milestone { withdrawn: true })
    )
    
    (ok (get target-amount milestone))
  )
)

(define-public (request-refund (campaign-id uint) (reason (string-ascii 100)))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (donation (unwrap! (map-get? donations { campaign-id: campaign-id, donor: tx-sender }) err-not-found))
      (existing-request (map-get? refund-requests { campaign-id: campaign-id, donor: tx-sender }))
    )
    (asserts! (is-none existing-request) err-refund-already-processed)
    (asserts! (or (not (get active campaign)) (not (get withdrawn campaign))) err-refund-not-allowed)
    
    (map-set refund-requests
      { campaign-id: campaign-id, donor: tx-sender }
      {
        amount: (get amount donation),
        matched-amount: (get matched-amount donation),
        request-block: stacks-block-height,
        reason: reason,
        approved: false,
        processed: false
      }
    )
    
    (ok true)
  )
)

(define-public (approve-refund (campaign-id uint) (donor principal))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (refund-request (unwrap! (map-get? refund-requests { campaign-id: campaign-id, donor: donor }) err-refund-not-found))
    )
    (asserts! (or (is-eq tx-sender (get creator campaign)) (is-eq tx-sender contract-owner)) err-owner-only)
    (asserts! (not (get processed refund-request)) err-refund-already-processed)
    
    (map-set refund-requests
      { campaign-id: campaign-id, donor: donor }
      (merge refund-request { approved: true })
    )
    
    (ok true)
  )
)

(define-public (process-refund (campaign-id uint))
  (let
    (
      (refund-request (unwrap! (map-get? refund-requests { campaign-id: campaign-id, donor: tx-sender }) err-refund-not-found))
      (refund-amount (get amount refund-request))
    )
    (asserts! (get approved refund-request) err-refund-not-allowed)
    (asserts! (not (get processed refund-request)) err-refund-already-processed)
    
    (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
    
    (map-set refund-requests
      { campaign-id: campaign-id, donor: tx-sender }
      (merge refund-request { processed: true })
    )
    
    (ok refund-amount)
  )
)

(define-public (auto-refund-cancelled-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (donation (unwrap! (map-get? donations { campaign-id: campaign-id, donor: tx-sender }) err-not-found))
      (refund-amount (get amount donation))
    )
    (asserts! (not (get active campaign)) err-refund-not-allowed)
    (asserts! (not (get withdrawn campaign)) err-refund-not-allowed)
    (asserts! (is-none (map-get? refund-requests { campaign-id: campaign-id, donor: tx-sender })) err-refund-already-processed)
    
    (map-set refund-requests
      { campaign-id: campaign-id, donor: tx-sender }
      {
        amount: refund-amount,
        matched-amount: (get matched-amount donation),
        request-block: stacks-block-height,
        reason: "Auto-refund for cancelled campaign",
        approved: true,
        processed: false
      }
    )
    
    (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
    
    (map-set refund-requests
      { campaign-id: campaign-id, donor: tx-sender }
      {
        amount: refund-amount,
        matched-amount: (get matched-amount donation),
        request-block: stacks-block-height,
        reason: "Auto-refund for cancelled campaign",
        approved: true,
        processed: true
      }
    )
    
    (ok refund-amount)
  )
)

(define-public (post-campaign-update 
  (campaign-id uint) 
  (title (string-ascii 100)) 
  (content (string-ascii 500)) 
  (update-type (string-ascii 20)))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (update-count-data (default-to { count: u0 } (map-get? campaign-update-count { campaign-id: campaign-id })))
      (update-id (get count update-count-data))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-owner-only)
    (asserts! (> (len title) u0) err-empty-update)
    (asserts! (> (len content) u0) err-empty-update)
    
    (map-set campaign-updates
      { campaign-id: campaign-id, update-id: update-id }
      {
        title: title,
        content: content,
        creator: tx-sender,
        block-height: stacks-block-height,
        update-type: update-type
      }
    )
    
    (map-set campaign-update-count
      { campaign-id: campaign-id }
      { count: (+ update-id u1) }
    )
    
    (ok update-id)
  )
)

(define-public (post-milestone-update (campaign-id uint) (milestone-id uint) (content (string-ascii 500)))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (milestone (unwrap! (map-get? campaign-milestones { campaign-id: campaign-id, milestone-id: milestone-id }) err-milestone-not-found))
      (update-count-data (default-to { count: u0 } (map-get? campaign-update-count { campaign-id: campaign-id })))
      (update-id (get count update-count-data))
      (milestone-title (get description milestone))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-owner-only)
    (asserts! (> (len content) u0) err-empty-update)
    
    (map-set campaign-updates
      { campaign-id: campaign-id, update-id: update-id }
      {
        title: milestone-title,
        content: content,
        creator: tx-sender,
        block-height: stacks-block-height,
        update-type: "milestone"
      }
    )
    
    (map-set campaign-update-count
      { campaign-id: campaign-id }
      { count: (+ update-id u1) }
    )
    
    (ok update-id)
  )
)

(define-public (create-reward-tier 
  (campaign-id uint) 
  (name (string-ascii 50)) 
  (description (string-ascii 200)) 
  (min-amount uint)
  (max-backers uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (tier-count-data (default-to { count: u0 } (map-get? campaign-tier-count { campaign-id: campaign-id })))
      (tier-id (get count tier-count-data))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-owner-only)
    (asserts! (get active campaign) err-campaign-ended)
    (asserts! (> min-amount u0) err-invalid-amount)
    (asserts! (> (len name) u0) err-invalid-tier)
    (asserts! (> max-backers u0) err-invalid-tier)
    
    (map-set reward-tiers
      { campaign-id: campaign-id, tier-id: tier-id }
      {
        name: name,
        description: description,
        min-amount: min-amount,
        max-backers: max-backers,
        current-backers: u0
      }
    )
    
    (map-set campaign-tier-count
      { campaign-id: campaign-id }
      { count: (+ tier-id u1) }
    )
    
    (ok tier-id)
  )
)

(define-public (claim-reward-tier (campaign-id uint) (tier-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (tier (unwrap! (map-get? reward-tiers { campaign-id: campaign-id, tier-id: tier-id }) err-tier-not-found))
      (donation (unwrap! (map-get? donations { campaign-id: campaign-id, donor: tx-sender }) err-not-found))
      (existing-reward (map-get? donor-rewards { campaign-id: campaign-id, donor: tx-sender }))
      (donation-amount (get amount donation))
    )
    (asserts! (is-none existing-reward) err-tier-exists)
    (asserts! (>= donation-amount (get min-amount tier)) err-invalid-amount)
    (asserts! (< (get current-backers tier) (get max-backers tier)) err-invalid-tier)
    
    (map-set donor-rewards
      { campaign-id: campaign-id, donor: tx-sender }
      { tier-id: tier-id, claimed: true }
    )
    
    (map-set reward-tiers
      { campaign-id: campaign-id, tier-id: tier-id }
      (merge tier { current-backers: (+ (get current-backers tier) u1) })
    )
    
    (ok tier-id)
  )
)

(define-public (update-tier-availability (campaign-id uint) (tier-id uint) (new-max-backers uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (tier (unwrap! (map-get? reward-tiers { campaign-id: campaign-id, tier-id: tier-id }) err-tier-not-found))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-owner-only)
    (asserts! (>= new-max-backers (get current-backers tier)) err-invalid-tier)
    
    (map-set reward-tiers
      { campaign-id: campaign-id, tier-id: tier-id }
      (merge tier { max-backers: new-max-backers })
    )
    
    (ok true)
  )
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-donation (campaign-id uint) (donor principal))
  (map-get? donations { campaign-id: campaign-id, donor: donor })
)

(define-read-only (get-campaign-donors (campaign-id uint))
  (map-get? campaign-donors { campaign-id: campaign-id })
)

(define-read-only (get-next-campaign-id)
  (var-get next-campaign-id)
)

(define-read-only (get-campaign-progress (campaign-id uint))
  (match (map-get? campaigns { campaign-id: campaign-id })
    campaign
      (some {
        total-raised: (+ (get total-donations campaign) (get total-matched campaign)),
        goal: (get goal campaign),
        percentage: (/ (* (+ (get total-donations campaign) (get total-matched campaign)) u100) (get goal campaign)),
        blocks-remaining: (if (> (get end-block campaign) stacks-block-height)
                            (- (get end-block campaign) stacks-block-height)
                            u0),
        active: (get active campaign)
      })
    none
  )
)

(define-read-only (calculate-match (campaign-id uint) (donation-amount uint))
  (match (map-get? campaigns { campaign-id: campaign-id })
    campaign
      (some (/ (* donation-amount (get match-ratio campaign)) u100))
    none
  )
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

(define-read-only (get-milestone (campaign-id uint) (milestone-id uint))
  (map-get? campaign-milestones { campaign-id: campaign-id, milestone-id: milestone-id })
)

(define-read-only (get-milestone-count (campaign-id uint))
  (map-get? campaign-milestone-count { campaign-id: campaign-id })
)

(define-read-only (get-milestone-progress (campaign-id uint) (milestone-id uint))
  (match (map-get? campaign-milestones { campaign-id: campaign-id, milestone-id: milestone-id })
    milestone
      (match (map-get? campaigns { campaign-id: campaign-id })
        campaign
          (some {
            description: (get description milestone),
            target-amount: (get target-amount milestone),
            current-amount: (+ (get total-donations campaign) (get total-matched campaign)),
            completed: (get completed milestone),
            completion-block: (get completion-block milestone),
            withdrawn: (get withdrawn milestone),
            percentage: (/ (* (+ (get total-donations campaign) (get total-matched campaign)) u100) (get target-amount milestone))
          })
        none
      )
    none
  )
)

(define-read-only (get-refund-request (campaign-id uint) (donor principal))
  (map-get? refund-requests { campaign-id: campaign-id, donor: donor })
)

(define-read-only (get-refund-status (campaign-id uint) (donor principal))
  (match (map-get? refund-requests { campaign-id: campaign-id, donor: donor })
    refund-request
      (some {
        amount: (get amount refund-request),
        matched-amount: (get matched-amount refund-request),
        request-block: (get request-block refund-request),
        reason: (get reason refund-request),
        approved: (get approved refund-request),
        processed: (get processed refund-request),
        eligible: (and (get approved refund-request) (not (get processed refund-request)))
      })
    none
  )
)

(define-read-only (get-reward-tier (campaign-id uint) (tier-id uint))
  (map-get? reward-tiers { campaign-id: campaign-id, tier-id: tier-id })
)

(define-read-only (get-campaign-tier-count (campaign-id uint))
  (map-get? campaign-tier-count { campaign-id: campaign-id })
)

(define-read-only (get-donor-reward (campaign-id uint) (donor principal))
  (map-get? donor-rewards { campaign-id: campaign-id, donor: donor })
)

(define-read-only (get-eligible-tiers (campaign-id uint) (donor principal))
  (let
    (
      (donation (map-get? donations { campaign-id: campaign-id, donor: donor }))
    )
    (match donation
      don
        (let
          (
            (donation-amount (get amount don))
            (tier-count-data (default-to { count: u0 } (map-get? campaign-tier-count { campaign-id: campaign-id })))
            (total-tiers (get count tier-count-data))
          )
          (some {
            donation-amount: donation-amount,
            total-tiers: total-tiers,
            has-claimed: (is-some (map-get? donor-rewards { campaign-id: campaign-id, donor: donor }))
          })
        )
      none
    )
  )
)

(define-read-only (get-campaign-update (campaign-id uint) (update-id uint))
  (map-get? campaign-updates { campaign-id: campaign-id, update-id: update-id })
)

(define-read-only (get-campaign-update-count (campaign-id uint))
  (map-get? campaign-update-count { campaign-id: campaign-id })
)

(define-read-only (get-campaign-updates-summary (campaign-id uint))
  (let
    (
      (update-count-data (default-to { count: u0 } (map-get? campaign-update-count { campaign-id: campaign-id })))
      (total-updates (get count update-count-data))
      (latest-update (if (> total-updates u0) 
                      (map-get? campaign-updates { campaign-id: campaign-id, update-id: (- total-updates u1) })
                      none))
    )
    {
      total-updates: total-updates,
      latest-update-block: (match latest-update
                            update (some (get block-height update))
                            none),
      has-updates: (> total-updates u0)
    }
  )
)
