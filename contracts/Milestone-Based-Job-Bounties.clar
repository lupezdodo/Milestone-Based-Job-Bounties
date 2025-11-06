(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1001))
(define-constant ERR_NOT_FOUND (err u1002))
(define-constant ERR_INVALID_STATE (err u1003))
(define-constant ERR_INSUFFICIENT_FUNDS (err u1004))
(define-constant ERR_ALREADY_EXISTS (err u1005))

(define-constant ERR_REVIEW_EXISTS (err u1006))
(define-constant ERR_CANNOT_REVIEW_SELF (err u1007))
(define-constant ERR_JOB_NOT_COMPLETED (err u1008))

(define-constant ERR_DISPUTE_EXISTS (err u1009))
(define-constant ERR_NOT_ARBITRATOR (err u1010))
(define-constant ERR_INVALID_VOTE (err u1011))
(define-constant ERR_DISPUTE_NOT_FOUND (err u1012))
(define-constant ERR_ALREADY_VOTED (err u1013))
(define-constant ERR_INSUFFICIENT_STAKE (err u1014))

(define-constant ARBITRATOR_STAKE u1000000)
(define-constant VOTES_REQUIRED u3)

(define-constant ERR_CANNOT_CANCEL (err u1015))
(define-constant ERR_ALREADY_CANCELLED (err u1016))


(define-data-var job-counter uint u0)
(define-data-var milestone-counter uint u0)

(define-map jobs
  { job-id: uint }
  {
    employer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    total-amount: uint,
    milestones: uint,
    contractor: (optional principal),
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map milestones
  { milestone-id: uint }
  {
    job-id: uint,
    description: (string-ascii 300),
    amount: uint,
    status: (string-ascii 20),
    submitted-at: (optional uint),
    approved-at: (optional uint)
  }
)

(define-map job-applications
  { job-id: uint, contractor: principal }
  {
    proposal: (string-ascii 500),
    applied-at: uint
  }
)

(define-map job-funds
  { job-id: uint }
  { amount: uint }
)

(define-public (post-job (title (string-ascii 100)) (description (string-ascii 500)) (milestone-descriptions (list 10 (string-ascii 300))) (milestone-amounts (list 10 uint)))
  (let (
    (job-id (+ (var-get job-counter) u1))
    (total-amount (fold + milestone-amounts u0))
    (milestone-count (len milestone-descriptions))
  )
    (asserts! (> milestone-count u0) ERR_INVALID_STATE)
    (asserts! (is-eq milestone-count (len milestone-amounts)) ERR_INVALID_STATE)
    (asserts! (>= (stx-get-balance tx-sender) total-amount) ERR_INSUFFICIENT_FUNDS)
    
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    
    (map-set jobs
      { job-id: job-id }
      {
        employer: tx-sender,
        title: title,
        description: description,
        total-amount: total-amount,
        milestones: milestone-count,
        contractor: none,
        status: "open",
        created-at: stacks-block-height
      }
    )
    
    (map-set job-funds { job-id: job-id } { amount: total-amount })
    
    (var-set job-counter job-id)
    

    (fold create-milestone-helper (list { description: (unwrap-panic (element-at milestone-descriptions u0)), amount: (unwrap-panic (element-at milestone-amounts u0)) }) job-id)
    
    (ok job-id)
  )
)

(define-private (create-milestone-helper (data { description: (string-ascii 300), amount: uint }) (job-id uint))
  (let (
    (milestone-id (+ (var-get milestone-counter) u1))
  )
    (map-set milestones
      { milestone-id: milestone-id }
      {
        job-id: job-id,
        description: (get description data),
        amount: (get amount data),
        status: "pending",
        submitted-at: none,
        approved-at: none
      }
    )
    (var-set milestone-counter milestone-id)
    job-id
  )
)

(define-public (apply-for-job (job-id uint) (proposal (string-ascii 500)))
  (let (
    (job (unwrap! (map-get? jobs { job-id: job-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq (get status job) "open") ERR_INVALID_STATE)
    (asserts! (is-none (map-get? job-applications { job-id: job-id, contractor: tx-sender })) ERR_ALREADY_EXISTS)
    
    (map-set job-applications
      { job-id: job-id, contractor: tx-sender }
      {
        proposal: proposal,
        applied-at: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (approve-contractor (job-id uint) (contractor principal))
  (let (
    (job (unwrap! (map-get? jobs { job-id: job-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get employer job)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status job) "open") ERR_INVALID_STATE)
    (asserts! (is-some (map-get? job-applications { job-id: job-id, contractor: contractor })) ERR_NOT_FOUND)
    
    (map-set jobs
      { job-id: job-id }
      (merge job { contractor: (some contractor), status: "in-progress" })
    )
    
    (ok true)
  )
)

(define-public (submit-milestone (milestone-id uint))
  (let (
    (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR_NOT_FOUND))
    (job (unwrap! (map-get? jobs { job-id: (get job-id milestone) }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (unwrap! (get contractor job) ERR_UNAUTHORIZED)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "pending") ERR_INVALID_STATE)
    
    (map-set milestones
      { milestone-id: milestone-id }
      (merge milestone { status: "submitted", submitted-at: (some stacks-block-height) })
    )
    
    (ok true)
  )
)

(define-public (approve-milestone (milestone-id uint))
  (let (
    (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR_NOT_FOUND))
    (job (unwrap! (map-get? jobs { job-id: (get job-id milestone) }) ERR_NOT_FOUND))
    (contractor (unwrap! (get contractor job) ERR_INVALID_STATE))
    (milestone-amount (get amount milestone))
  )
    (asserts! (is-eq tx-sender (get employer job)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "submitted") ERR_INVALID_STATE)
    
    (try! (as-contract (stx-transfer? milestone-amount tx-sender contractor)))
    
    (map-set milestones
      { milestone-id: milestone-id }
      (merge milestone { status: "approved", approved-at: (some stacks-block-height) })
    )
    
    (let (
      (job-fund (unwrap! (map-get? job-funds { job-id: (get job-id milestone) }) ERR_NOT_FOUND))
      (remaining-amount (- (get amount job-fund) milestone-amount))
    )
      (map-set job-funds { job-id: (get job-id milestone) } { amount: remaining-amount })
      
      (if (is-eq remaining-amount u0)
        (map-set jobs
          { job-id: (get job-id milestone) }
          (merge job { status: "completed" })
        )
        true
      )
    )
    
    (ok true)
  )
)

(define-read-only (get-job (job-id uint))
  (map-get? jobs { job-id: job-id })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? milestones { milestone-id: milestone-id })
)

(define-read-only (get-job-application (job-id uint) (contractor principal))
  (map-get? job-applications { job-id: job-id, contractor: contractor })
)

(define-read-only (get-job-funds (job-id uint))
  (map-get? job-funds { job-id: job-id })
)

(define-read-only (get-job-counter)
  (var-get job-counter)
)

(define-read-only (get-milestone-counter)
  (var-get milestone-counter)
)

(define-map user-reputation
  { user: principal }
  {
    total-jobs: uint,
    completed-jobs: uint,
    total-milestones: uint,
    approved-milestones: uint,
    total-earnings: uint,
    total-payments: uint,
    join-date: uint
  }
)

(define-public (update-reputation-on-job-completion (job-id uint))
  (let (
    (job (unwrap! (map-get? jobs { job-id: job-id }) ERR_NOT_FOUND))
    (employer (get employer job))
    (contractor (unwrap! (get contractor job) ERR_INVALID_STATE))
    (job-amount (get total-amount job))
  )
    (asserts! (is-eq (get status job) "completed") ERR_INVALID_STATE)
    
    (let (
      (employer-rep (default-to 
        { total-jobs: u0, completed-jobs: u0, total-milestones: u0, 
          approved-milestones: u0, total-earnings: u0, total-payments: u0, 
          join-date: stacks-block-height }
        (map-get? user-reputation { user: employer })))
      (contractor-rep (default-to 
        { total-jobs: u0, completed-jobs: u0, total-milestones: u0, 
          approved-milestones: u0, total-earnings: u0, total-payments: u0, 
          join-date: stacks-block-height }
        (map-get? user-reputation { user: contractor })))
    )
      (map-set user-reputation { user: employer }
        (merge employer-rep {
          total-jobs: (+ (get total-jobs employer-rep) u1),
          completed-jobs: (+ (get completed-jobs employer-rep) u1),
          total-payments: (+ (get total-payments employer-rep) job-amount)
        }))
      
      (map-set user-reputation { user: contractor }
        (merge contractor-rep {
          total-jobs: (+ (get total-jobs contractor-rep) u1),
          completed-jobs: (+ (get completed-jobs contractor-rep) u1),
          total-earnings: (+ (get total-earnings contractor-rep) job-amount)
        }))
    )
    
    (ok true)
  )
)

(define-public (update-milestone-reputation (milestone-id uint))
  (let (
    (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR_NOT_FOUND))
    (job (unwrap! (map-get? jobs { job-id: (get job-id milestone) }) ERR_NOT_FOUND))
    (contractor (unwrap! (get contractor job) ERR_INVALID_STATE))
  )
    (asserts! (is-eq (get status milestone) "approved") ERR_INVALID_STATE)
    
    (let (
      (contractor-rep (default-to 
        { total-jobs: u0, completed-jobs: u0, total-milestones: u0, 
          approved-milestones: u0, total-earnings: u0, total-payments: u0, 
          join-date: stacks-block-height }
        (map-get? user-reputation { user: contractor })))
    )
      (map-set user-reputation { user: contractor }
        (merge contractor-rep {
          total-milestones: (+ (get total-milestones contractor-rep) u1),
          approved-milestones: (+ (get approved-milestones contractor-rep) u1)
        }))
    )
    
    (ok true)
  )
)

(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation { user: user })
)

(define-read-only (calculate-completion-rate (user principal))
  (let (
    (rep (map-get? user-reputation { user: user }))
  )
    (match rep
      reputation
        (if (> (get total-jobs reputation) u0)
          (ok (/ (* (get completed-jobs reputation) u100) (get total-jobs reputation)))
          (ok u0))
      (ok u0))
  )
)

(define-read-only (calculate-milestone-success-rate (user principal))
  (let (
    (rep (map-get? user-reputation { user: user }))
  )
    (match rep
      reputation
        (if (> (get total-milestones reputation) u0)
          (ok (/ (* (get approved-milestones reputation) u100) (get total-milestones reputation)))
          (ok u0))
      (ok u0))
  )
)


(define-map job-reviews
  { job-id: uint, reviewer: principal, reviewee: principal }
  {
    rating: uint,
    review-text: (string-ascii 300),
    created-at: uint
  }
)

(define-map user-rating-summary
  { user: principal }
  {
    total-ratings: uint,
    rating-sum: uint,
    review-count: uint
  }
)

(define-public (submit-job-review (job-id uint) (reviewee principal) (rating uint) (review-text (string-ascii 300)))
  (let (
    (job (unwrap! (map-get? jobs { job-id: job-id }) ERR_NOT_FOUND))
    (employer (get employer job))
    (contractor (unwrap! (get contractor job) ERR_INVALID_STATE))
  )
    (asserts! (is-eq (get status job) "completed") ERR_JOB_NOT_COMPLETED)
    (asserts! (<= rating u5) ERR_INVALID_STATE)
    (asserts! (> rating u0) ERR_INVALID_STATE)
    (asserts! (not (is-eq tx-sender reviewee)) ERR_CANNOT_REVIEW_SELF)
    (asserts! (or (and (is-eq tx-sender employer) (is-eq reviewee contractor))
                  (and (is-eq tx-sender contractor) (is-eq reviewee employer))) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? job-reviews { job-id: job-id, reviewer: tx-sender, reviewee: reviewee })) ERR_REVIEW_EXISTS)
    
    (map-set job-reviews
      { job-id: job-id, reviewer: tx-sender, reviewee: reviewee }
      {
        rating: rating,
        review-text: review-text,
        created-at: stacks-block-height
      }
    )
    
    (let (
      (current-summary (default-to { total-ratings: u0, rating-sum: u0, review-count: u0 }
                                   (map-get? user-rating-summary { user: reviewee })))
    )
      (map-set user-rating-summary { user: reviewee }
        {
          total-ratings: (+ (get total-ratings current-summary) u1),
          rating-sum: (+ (get rating-sum current-summary) rating),
          review-count: (+ (get review-count current-summary) u1)
        }
      )
    )
    
    (ok true)
  )
)

(define-read-only (get-job-review (job-id uint) (reviewer principal) (reviewee principal))
  (map-get? job-reviews { job-id: job-id, reviewer: reviewer, reviewee: reviewee })
)

(define-read-only (get-user-rating-summary (user principal))
  (map-get? user-rating-summary { user: user })
)

(define-read-only (calculate-average-rating (user principal))
  (let (
    (summary (map-get? user-rating-summary { user: user }))
  )
    (match summary
      data
        (if (> (get total-ratings data) u0)
          (ok (/ (get rating-sum data) (get total-ratings data)))
          (ok u0))
      (ok u0))
  )
)


(define-map milestone-disputes
  { dispute-id: uint }
  {
    milestone-id: uint,
    raised-by: principal,
    reason: (string-ascii 300),
    votes-approve: uint,
    votes-reject: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map dispute-votes
  { dispute-id: uint, arbitrator: principal }
  { vote: bool, voted-at: uint }
)

(define-map registered-arbitrators
  { arbitrator: principal }
  { stake: uint, cases-resolved: uint, reputation: uint }
)

(define-data-var dispute-counter uint u0)

(define-public (register-as-arbitrator)
  (let (
    (existing (map-get? registered-arbitrators { arbitrator: tx-sender }))
  )
    (asserts! (is-none existing) ERR_ALREADY_EXISTS)
    (asserts! (>= (stx-get-balance tx-sender) ARBITRATOR_STAKE) ERR_INSUFFICIENT_STAKE)
    (try! (stx-transfer? ARBITRATOR_STAKE tx-sender (as-contract tx-sender)))
    (map-set registered-arbitrators { arbitrator: tx-sender }
      { stake: ARBITRATOR_STAKE, cases-resolved: u0, reputation: u100 })
    (ok true)
  )
)

(define-public (raise-dispute (milestone-id uint) (reason (string-ascii 300)))
  (let (
    (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR_NOT_FOUND))
    (job (unwrap! (map-get? jobs { job-id: (get job-id milestone) }) ERR_NOT_FOUND))
    (dispute-id (+ (var-get dispute-counter) u1))
  )
    (asserts! (or (is-eq tx-sender (get employer job))
                  (is-eq tx-sender (unwrap! (get contractor job) ERR_UNAUTHORIZED))) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "submitted") ERR_INVALID_STATE)
    (map-set milestone-disputes { dispute-id: dispute-id }
      {
        milestone-id: milestone-id,
        raised-by: tx-sender,
        reason: reason,
        votes-approve: u0,
        votes-reject: u0,
        status: "active",
        created-at: stacks-block-height
      })
    (var-set dispute-counter dispute-id)
    (ok dispute-id)
  )
)

(define-public (vote-on-dispute (dispute-id uint) (approve bool))
  (let (
    (dispute (unwrap! (map-get? milestone-disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
    (arbitrator-data (unwrap! (map-get? registered-arbitrators { arbitrator: tx-sender }) ERR_NOT_ARBITRATOR))
  )
    (asserts! (is-eq (get status dispute) "active") ERR_INVALID_STATE)
    (asserts! (is-none (map-get? dispute-votes { dispute-id: dispute-id, arbitrator: tx-sender })) ERR_ALREADY_VOTED)
    (map-set dispute-votes { dispute-id: dispute-id, arbitrator: tx-sender }
      { vote: approve, voted-at: stacks-block-height })
    (map-set milestone-disputes { dispute-id: dispute-id }
      (merge dispute {
        votes-approve: (if approve (+ (get votes-approve dispute) u1) (get votes-approve dispute)),
        votes-reject: (if approve (get votes-reject dispute) (+ (get votes-reject dispute) u1))
      }))
    (ok true)
  )
)

(define-public (resolve-dispute (dispute-id uint))
  (let (
    (dispute (unwrap! (map-get? milestone-disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
    (milestone (unwrap! (map-get? milestones { milestone-id: (get milestone-id dispute) }) ERR_NOT_FOUND))
    (total-votes (+ (get votes-approve dispute) (get votes-reject dispute)))
  )
    (asserts! (is-eq (get status dispute) "active") ERR_INVALID_STATE)
    (asserts! (>= total-votes VOTES_REQUIRED) ERR_INVALID_STATE)
    (if (> (get votes-approve dispute) (get votes-reject dispute))
      (begin
        (try! (approve-milestone (get milestone-id dispute)))
        (map-set milestone-disputes { dispute-id: dispute-id }
          (merge dispute { status: "resolved-approved" }))
        (ok true))
      (begin
        (map-set milestones { milestone-id: (get milestone-id dispute) }
          (merge milestone { status: "rejected" }))
        (map-set milestone-disputes { dispute-id: dispute-id }
          (merge dispute { status: "resolved-rejected" }))
        (ok false))
    )
  )
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? milestone-disputes { dispute-id: dispute-id })
)

(define-read-only (get-arbitrator (arbitrator principal))
  (map-get? registered-arbitrators { arbitrator: arbitrator })
)

(define-read-only (get-vote (dispute-id uint) (arbitrator principal))
  (map-get? dispute-votes { dispute-id: dispute-id, arbitrator: arbitrator })
)

(define-map job-cancellations
  { job-id: uint }
  {
    cancelled-by: principal,
    reason: (string-ascii 300),
    employer-refund: uint,
    contractor-compensation: uint,
    cancelled-at: uint
  }
)

(define-public (cancel-job (job-id uint) (reason (string-ascii 300)))
  (let (
    (job (unwrap! (map-get? jobs { job-id: job-id }) ERR_NOT_FOUND))
    (contractor (unwrap! (get contractor job) ERR_INVALID_STATE))
    (job-fund (unwrap! (map-get? job-funds { job-id: job-id }) ERR_NOT_FOUND))
    (remaining-funds (get amount job-fund))
    (cancellation-fee (/ remaining-funds u20))
    (employer-refund (- remaining-funds cancellation-fee))
  )
    (asserts! (is-eq tx-sender (get employer job)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status job) "in-progress") ERR_CANNOT_CANCEL)
    (asserts! (is-none (map-get? job-cancellations { job-id: job-id })) ERR_ALREADY_CANCELLED)
    (asserts! (> remaining-funds u0) ERR_INSUFFICIENT_FUNDS)
    (try! (as-contract (stx-transfer? employer-refund tx-sender (get employer job))))
    (try! (as-contract (stx-transfer? cancellation-fee tx-sender contractor)))
    (map-set jobs { job-id: job-id } (merge job { status: "cancelled" }))
    (map-set job-funds { job-id: job-id } { amount: u0 })
    (map-set job-cancellations { job-id: job-id }
      {
        cancelled-by: tx-sender,
        reason: reason,
        employer-refund: employer-refund,
        contractor-compensation: cancellation-fee,
        cancelled-at: stacks-block-height
      })
    (ok { refund: employer-refund, compensation: cancellation-fee })
  )
)

(define-read-only (get-cancellation-details (job-id uint))
  (map-get? job-cancellations { job-id: job-id })
)

(define-read-only (calculate-cancellation-refunds (job-id uint))
  (let (
    (job-fund (map-get? job-funds { job-id: job-id }))
  )
    (match job-fund
      fund
        (let (
          (remaining (get amount fund))
          (fee (/ remaining u20))
          (refund (- remaining fee))
        )
          (ok { employer-refund: refund, contractor-compensation: fee }))
      ERR_NOT_FOUND)
  )
)