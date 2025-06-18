(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-campaign-ended (err u104))
(define-constant err-campaign-not-ended (err u105))
(define-constant err-already-withdrawn (err u106))
(define-constant err-no-donations (err u107))

(define-map campaigns
  { campaign-id: uint }
  {
    creator: principal,
    beneficiary: principal,
    matcher: principal,
    goal: uint,
    match-ratio: uint,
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

(define-data-var next-campaign-id uint u1)

(define-public (create-campaign 
  (beneficiary principal)
  (matcher principal)
  (goal uint)
  (match-ratio uint)
  (duration uint))
  (let
    (
      (campaign-id (var-get next-campaign-id))
      (end-block (+ stacks-block-height duration))
    )
    (asserts! (> goal u0) err-invalid-amount)
    (asserts! (> match-ratio u0) err-invalid-amount)
    (asserts! (<= match-ratio u200) err-invalid-amount)
    (asserts! (> duration u0) err-invalid-amount)
    
    (map-set campaigns
      { campaign-id: campaign-id }
      {
        creator: tx-sender,
        beneficiary: beneficiary,
        matcher: matcher,
        goal: goal,
        match-ratio: match-ratio,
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
    
    (var-set next-campaign-id (+ campaign-id u1))
    (ok campaign-id)
  )
)

(define-public (donate (campaign-id uint) (amount uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (existing-donation (map-get? donations { campaign-id: campaign-id, donor: tx-sender }))
      (match-amount (/ (* amount (get match-ratio campaign)) u100))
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
            matched-amount: (+ (get matched-amount some-donation) match-amount),
            stacks-block-height: stacks-block-height
          }
        )
      (begin
        (map-set donations
          { campaign-id: campaign-id, donor: tx-sender }
          {
            amount: amount,
            matched-amount: match-amount,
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
        total-matched: (+ (get total-matched campaign) match-amount)
      })
    )
    
    (ok { donated: amount, matched: match-amount })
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