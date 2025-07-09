(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1001))
(define-constant ERR_NOT_FOUND (err u1002))
(define-constant ERR_INVALID_STATE (err u1003))
(define-constant ERR_INSUFFICIENT_FUNDS (err u1004))
(define-constant ERR_ALREADY_EXISTS (err u1005))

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
