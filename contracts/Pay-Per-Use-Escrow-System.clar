(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-invalid-status (err u106))
(define-constant err-task-not-completed (err u107))
(define-constant err-already-verified (err u108))

(define-constant reputation-base-score u1000)
(define-constant task-completion-bonus u10)
(define-constant dispute-penalty u50)
(define-constant timely-verification-bonus u5)
(define-constant late-verification-penalty u20)

(define-data-var next-escrow-id uint u1)

(define-map escrows
  { escrow-id: uint }
  {
    client: principal,
    freelancer: principal,
    amount-per-task: uint,
    total-tasks: uint,
    completed-tasks: uint,
    verified-tasks: uint,
    total-deposited: uint,
    total-released: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map task-submissions
  { escrow-id: uint, task-id: uint }
  {
    freelancer: principal,
    submitted-at: uint,
    verification-deadline: uint,
    is-verified: bool,
    is-disputed: bool,
    evidence-hash: (optional (string-ascii 64))
  }
)

(define-map escrow-balances
  { escrow-id: uint }
  { balance: uint }
)

(define-map user-escrows
  { user: principal }
  { escrow-ids: (list 100 uint) }
)

(define-public (create-escrow (freelancer principal) (amount-per-task uint) (total-tasks uint))
  (let
    (
      (escrow-id (var-get next-escrow-id))
      (total-amount (* amount-per-task total-tasks))
    )
    (asserts! (> amount-per-task u0) err-invalid-amount)
    (asserts! (> total-tasks u0) err-invalid-amount)
    (asserts! (>= (stx-get-balance tx-sender) total-amount) err-insufficient-funds)
    
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    
    (map-set escrows
      { escrow-id: escrow-id }
      {
        client: tx-sender,
        freelancer: freelancer,
        amount-per-task: amount-per-task,
        total-tasks: total-tasks,
        completed-tasks: u0,
        verified-tasks: u0,
        total-deposited: total-amount,
        total-released: u0,
        created-at: stacks-block-height,
        is-active: true
      }
    )
    
    (map-set escrow-balances
      { escrow-id: escrow-id }
      { balance: total-amount }
    )
    
    (unwrap-panic (update-user-escrows tx-sender escrow-id))
    (unwrap-panic (update-user-escrows freelancer escrow-id))
    
    (var-set next-escrow-id (+ escrow-id u1))
    (ok escrow-id)
  )
)

(define-public (submit-task (escrow-id uint) (task-id uint) (evidence-hash (optional (string-ascii 64))))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (verification-deadline (+ stacks-block-height u144))
    )
    (asserts! (get is-active escrow) err-invalid-status)
    (asserts! (is-eq tx-sender (get freelancer escrow)) err-unauthorized)
    (asserts! (<= task-id (get total-tasks escrow)) err-invalid-amount)
    (asserts! (is-none (map-get? task-submissions { escrow-id: escrow-id, task-id: task-id })) err-already-exists)
    
    (map-set task-submissions
      { escrow-id: escrow-id, task-id: task-id }
      {
        freelancer: tx-sender,
        submitted-at: stacks-block-height,
        verification-deadline: verification-deadline,
        is-verified: false,
        is-disputed: false,
        evidence-hash: evidence-hash
      }
    )
    
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { completed-tasks: (+ (get completed-tasks escrow) u1) })
    )
    
    (ok true)
  )
)

(define-public (verify-task (escrow-id uint) (task-id uint) (approve bool))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (task (unwrap! (map-get? task-submissions { escrow-id: escrow-id, task-id: task-id }) err-not-found))
    )
    (asserts! (get is-active escrow) err-invalid-status)
    (asserts! (is-eq tx-sender (get client escrow)) err-unauthorized)
    (asserts! (not (get is-verified task)) err-already-verified)
    
    (if approve
      (begin
        (try! (release-payment escrow-id))
        (map-set task-submissions
          { escrow-id: escrow-id, task-id: task-id }
          (merge task { is-verified: true })
        )
        (map-set escrows
          { escrow-id: escrow-id }
          (merge escrow { verified-tasks: (+ (get verified-tasks escrow) u1) })
        )
      )
      (map-set task-submissions
        { escrow-id: escrow-id, task-id: task-id }
        (merge task { is-disputed: true })
      )
    )
    (ok approve)
  )
)

(define-public (auto-release-payment (escrow-id uint) (task-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (task (unwrap! (map-get? task-submissions { escrow-id: escrow-id, task-id: task-id }) err-not-found))
    )
    (asserts! (get is-active escrow) err-invalid-status)
    (asserts! (not (get is-verified task)) err-already-verified)
    (asserts! (not (get is-disputed task)) err-invalid-status)
    (asserts! (>= stacks-block-height (get verification-deadline task)) err-unauthorized)
    
    (try! (release-payment escrow-id))
    
    (map-set task-submissions
      { escrow-id: escrow-id, task-id: task-id }
      (merge task { is-verified: true })
    )
    
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { verified-tasks: (+ (get verified-tasks escrow) u1) })
    )
    
    (ok true)
  )
)

(define-public (dispute-resolution (escrow-id uint) (task-id uint) (release-payment-flag bool))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (task (unwrap! (map-get? task-submissions { escrow-id: escrow-id, task-id: task-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get is-disputed task) err-invalid-status)
    
    (if release-payment-flag
      (begin
        (try! (release-payment escrow-id))
        (map-set escrows
          { escrow-id: escrow-id }
          (merge escrow { verified-tasks: (+ (get verified-tasks escrow) u1) })
        )
      )
      true
    )
    
    (map-set task-submissions
      { escrow-id: escrow-id, task-id: task-id }
      (merge task { is-disputed: false, is-verified: release-payment-flag })
    )
    
    (ok release-payment-flag)
  )
)

(define-public (withdraw-remaining-funds (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (balance-info (unwrap! (map-get? escrow-balances { escrow-id: escrow-id }) err-not-found))
      (remaining-balance (get balance balance-info))
    )
    (asserts! (is-eq tx-sender (get client escrow)) err-unauthorized)
    (asserts! (> remaining-balance u0) err-insufficient-funds)
    (asserts! (is-eq (get completed-tasks escrow) (get total-tasks escrow)) err-task-not-completed)
    
    (try! (as-contract (stx-transfer? remaining-balance tx-sender (get client escrow))))
    
    (map-set escrow-balances
      { escrow-id: escrow-id }
      { balance: u0 }
    )
    
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { is-active: false })
    )
    
    (ok remaining-balance)
  )
)

(define-private (release-payment (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (balance-info (unwrap! (map-get? escrow-balances { escrow-id: escrow-id }) err-not-found))
      (payment-amount (get amount-per-task escrow))
      (current-balance (get balance balance-info))
    )
    (asserts! (>= current-balance payment-amount) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? payment-amount tx-sender (get freelancer escrow))))
    
    (map-set escrow-balances
      { escrow-id: escrow-id }
      { balance: (- current-balance payment-amount) }
    )
    
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { total-released: (+ (get total-released escrow) payment-amount) })
    )
    
    (ok payment-amount)
  )
)

(define-private (update-user-escrows (user principal) (escrow-id uint))
  (let
    (
      (current-escrows (default-to { escrow-ids: (list) } (map-get? user-escrows { user: user })))
      (updated-list (unwrap! (as-max-len? (append (get escrow-ids current-escrows) escrow-id) u100) err-invalid-amount))
    )
    (map-set user-escrows
      { user: user }
      { escrow-ids: updated-list }
    )
    (ok true)
  )
)

(define-read-only (get-escrow (escrow-id uint))
  (map-get? escrows { escrow-id: escrow-id })
)

(define-read-only (get-task (escrow-id uint) (task-id uint))
  (map-get? task-submissions { escrow-id: escrow-id, task-id: task-id })
)

(define-read-only (get-escrow-balance (escrow-id uint))
  (map-get? escrow-balances { escrow-id: escrow-id })
)

(define-read-only (get-user-escrows (user principal))
  (map-get? user-escrows { user: user })
)

(define-read-only (get-next-escrow-id)
  (var-get next-escrow-id)
)

(define-map user-reputation
  { user: principal }
  {
    score: uint,
    total-escrows: uint,
    completed-tasks: uint,
    disputes-raised: uint,
    disputes-won: uint,
    avg-verification-time: uint,
    last-activity: uint
  }
)

(define-public (update-freelancer-reputation (freelancer principal) (escrow-id uint) (bonus-points uint))
  (let
    (
      (current-rep (default-to 
        { score: reputation-base-score, total-escrows: u0, completed-tasks: u0, 
          disputes-raised: u0, disputes-won: u0, avg-verification-time: u0, last-activity: u0 }
        (map-get? user-reputation { user: freelancer })))
      (new-score (+ (get score current-rep) bonus-points))
    )
    (map-set user-reputation
      { user: freelancer }
      (merge current-rep {
        score: new-score,
        completed-tasks: (+ (get completed-tasks current-rep) u1),
        last-activity: stacks-block-height
      })
    )
    (ok new-score)
  )
)

(define-public (update-client-reputation (client principal) (verification-time uint) (disputed bool))
  (let
    (
      (current-rep (default-to 
        { score: reputation-base-score, total-escrows: u0, completed-tasks: u0, 
          disputes-raised: u0, disputes-won: u0, avg-verification-time: u0, last-activity: u0 }
        (map-get? user-reputation { user: client })))
      (time-bonus (if (<= verification-time u72) timely-verification-bonus u0))
      (time-penalty (if (> verification-time u144) late-verification-penalty u0))
      (dispute-adjustment (if disputed (- u0 dispute-penalty) u0))
      (score-change (- (+ time-bonus) (+ time-penalty dispute-adjustment)))
      (new-score (+ (get score current-rep) score-change))
      (new-avg-time (/ (+ (* (get avg-verification-time current-rep) (get completed-tasks current-rep)) verification-time) 
                       (+ (get completed-tasks current-rep) u1)))
    )
    (map-set user-reputation
      { user: client }
      (merge current-rep {
        score: new-score,
        completed-tasks: (+ (get completed-tasks current-rep) u1),
        avg-verification-time: new-avg-time,
        last-activity: stacks-block-height
      })
    )
    (ok new-score)
  )
)

(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation { user: user })
)

(define-read-only (get-reputation-score (user principal))
  (match (map-get? user-reputation { user: user })
    rep-data (get score rep-data)
    reputation-base-score
  )
)

(define-read-only (calculate-trust-level (user principal))
  (let ((score (get-reputation-score user)))
    (if (>= score u1500) "excellent"
      (if (>= score u1200) "good"
        (if (>= score u800) "average"
          "below-average")))
  )
)

(define-map milestone-bonuses
  { escrow-id: uint }
  {
    bonus-pool: uint,
    early-completion-bonus: uint,
    quality-streak-bonus: uint,
    streak-threshold: uint,
    early-completion-threshold: uint,
    total-bonuses-paid: uint
  }
)

(define-map freelancer-milestones
  { escrow-id: uint }
  {
    current-streak: uint,
    max-streak: uint,
    early-completions: uint,
    total-bonus-earned: uint,
    last-task-submitted: uint
  }
)

(define-public (set-milestone-bonuses (escrow-id uint) (bonus-amount uint) (early-bonus uint) 
                                     (quality-bonus uint) (streak-req uint) (early-req uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get client escrow)) err-unauthorized)
    (asserts! (get is-active escrow) err-invalid-status)
    (asserts! (> bonus-amount u0) err-invalid-amount)
    (asserts! (>= (stx-get-balance tx-sender) bonus-amount) err-insufficient-funds)
    
    (try! (stx-transfer? bonus-amount tx-sender (as-contract tx-sender)))
    
    (map-set milestone-bonuses
      { escrow-id: escrow-id }
      {
        bonus-pool: bonus-amount,
        early-completion-bonus: early-bonus,
        quality-streak-bonus: quality-bonus,
        streak-threshold: streak-req,
        early-completion-threshold: early-req,
        total-bonuses-paid: u0
      }
    )
    
    (map-set freelancer-milestones
      { escrow-id: escrow-id }
      {
        current-streak: u0,
        max-streak: u0,
        early-completions: u0,
        total-bonus-earned: u0,
        last-task-submitted: u0
      }
    )
    
    (ok true)
  )
)

(define-public (trigger-milestone-check (escrow-id uint) (task-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (task (unwrap! (map-get? task-submissions { escrow-id: escrow-id, task-id: task-id }) err-not-found))
      (bonus-info (map-get? milestone-bonuses { escrow-id: escrow-id }))
      (milestone-info (map-get? freelancer-milestones { escrow-id: escrow-id }))
    )
    (asserts! (get is-verified task) err-invalid-status)
    (asserts! (is-some bonus-info) err-not-found)
    (asserts! (is-some milestone-info) err-not-found)
    
    (let
      (
        (bonuses (unwrap-panic bonus-info))
        (milestones (unwrap-panic milestone-info))
        (task-time (- (get submitted-at task) (get last-task-submitted milestones)))
        (is-early (< task-time (get early-completion-threshold bonuses)))
        (new-streak (if is-early (+ (get current-streak milestones) u1) u0))
        (earned-bonus (calculate-bonus-amount bonuses milestones new-streak is-early))
      )
      
      (if (and (> earned-bonus u0) (<= earned-bonus (- (get bonus-pool bonuses) (get total-bonuses-paid bonuses))))
        (begin
          (try! (as-contract (stx-transfer? earned-bonus tx-sender (get freelancer escrow))))
          
          (map-set milestone-bonuses
            { escrow-id: escrow-id }
            (merge bonuses { total-bonuses-paid: (+ (get total-bonuses-paid bonuses) earned-bonus) })
          )
          
          (map-set freelancer-milestones
            { escrow-id: escrow-id }
            (merge milestones {
              current-streak: new-streak,
              max-streak: (if (> new-streak (get max-streak milestones)) new-streak (get max-streak milestones)),
              early-completions: (if is-early (+ (get early-completions milestones) u1) (get early-completions milestones)),
              total-bonus-earned: (+ (get total-bonus-earned milestones) earned-bonus),
              last-task-submitted: (get submitted-at task)
            })
          )
        )
        (map-set freelancer-milestones
          { escrow-id: escrow-id }
          (merge milestones {
            current-streak: new-streak,
            last-task-submitted: (get submitted-at task)
          })
        )
      )
      
      (ok earned-bonus)
    )
  )
)

(define-private (calculate-bonus-amount (bonuses (tuple (bonus-pool uint) (early-completion-bonus uint) 
                                                       (quality-streak-bonus uint) (streak-threshold uint) 
                                                       (early-completion-threshold uint) (total-bonuses-paid uint)))
                                       (milestones (tuple (current-streak uint) (max-streak uint) 
                                                         (early-completions uint) (total-bonus-earned uint) 
                                                         (last-task-submitted uint)))
                                       (new-streak uint) (is-early bool))
  (let
    (
      (early-bonus (if is-early (get early-completion-bonus bonuses) u0))
      (streak-bonus (if (and (> new-streak u0) (is-eq (mod new-streak (get streak-threshold bonuses)) u0))
                        (get quality-streak-bonus bonuses) u0))
    )
    (+ early-bonus streak-bonus)
  )
)

(define-read-only (get-milestone-bonuses (escrow-id uint))
  (map-get? milestone-bonuses { escrow-id: escrow-id })
)

(define-read-only (get-freelancer-milestones (escrow-id uint))
  (map-get? freelancer-milestones { escrow-id: escrow-id })
)

(define-read-only (get-available-bonus-pool (escrow-id uint))
  (match (map-get? milestone-bonuses { escrow-id: escrow-id })
    bonus-info (- (get bonus-pool bonus-info) (get total-bonuses-paid bonus-info))
    u0
  )
)

(define-data-var next-template-id uint u1)

(define-map escrow-templates
  { template-id: uint }
  {
    creator: principal,
    name: (string-ascii 64),
    category: (string-ascii 32),
    amount-per-task: uint,
    total-tasks: uint,
    verification-period: uint,
    auto-milestone-bonus: uint,
    early-bonus: uint,
    quality-bonus: uint,
    streak-threshold: uint,
    usage-count: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map template-categories
  { category: (string-ascii 32) }
  { template-count: uint }
)

(define-public (create-template (name (string-ascii 64)) (category (string-ascii 32))
                               (amount-per-task uint) (total-tasks uint) (verification-period uint)
                               (milestone-bonus uint) (early-bonus uint) (quality-bonus uint) (streak-req uint))
  (let ((template-id (var-get next-template-id)))
    (asserts! (> amount-per-task u0) err-invalid-amount)
    (asserts! (> total-tasks u0) err-invalid-amount)
    (asserts! (> verification-period u0) err-invalid-amount)
    
    (map-set escrow-templates
      { template-id: template-id }
      {
        creator: tx-sender,
        name: name,
        category: category,
        amount-per-task: amount-per-task,
        total-tasks: total-tasks,
        verification-period: verification-period,
        auto-milestone-bonus: milestone-bonus,
        early-bonus: early-bonus,
        quality-bonus: quality-bonus,
        streak-threshold: streak-req,
        usage-count: u0,
        is-active: true,
        created-at: stacks-block-height
      })
    
    (let ((current-count (default-to u0 (get template-count (map-get? template-categories { category: category })))))
      (map-set template-categories { category: category } { template-count: (+ current-count u1) }))
    
    (var-set next-template-id (+ template-id u1))
    (ok template-id)))

(define-public (create-escrow-from-template (template-id uint) (freelancer principal))
  (let ((template (unwrap! (map-get? escrow-templates { template-id: template-id }) err-not-found)))
    (asserts! (get is-active template) err-invalid-status)
    
    (let ((escrow-id (unwrap! (create-escrow freelancer 
                                           (get amount-per-task template) 
                                           (get total-tasks template)) err-invalid-amount)))
      
      (if (> (get auto-milestone-bonus template) u0)
        (unwrap! (set-milestone-bonuses escrow-id 
                                       (get auto-milestone-bonus template)
                                       (get early-bonus template)
                                       (get quality-bonus template)
                                       (get streak-threshold template)
                                       (get verification-period template)) err-insufficient-funds)
        true)
      
      (map-set escrow-templates
        { template-id: template-id }
        (merge template { usage-count: (+ (get usage-count template) u1) }))
      
      (ok escrow-id))))

(define-read-only (get-template (template-id uint))
  (map-get? escrow-templates { template-id: template-id }))

(define-read-only (get-category-stats (category (string-ascii 32)))
  (map-get? template-categories { category: category }))


  (define-map installment-plans
  { escrow-id: uint }
  {
    total-installments: uint,
    completed-installments: uint,
    amount-per-installment: uint,
    interval-blocks: uint,
    last-payment-block: uint,
    next-payment-due: uint,
    total-funded: uint,
    is-plan-active: bool
  }
)

(define-map installment-history
  { escrow-id: uint, installment-number: uint }
  {
    amount: uint,
    paid-at: uint,
    funded-by: principal
  }
)

(define-public (setup-installment-plan (escrow-id uint) (num-installments uint) (interval-blocks uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (total-amount (get total-deposited escrow))
      (installment-amount (/ total-amount num-installments))
      (first-payment-amount (+ installment-amount (mod total-amount num-installments)))
    )
    (asserts! (is-eq tx-sender (get client escrow)) err-unauthorized)
    (asserts! (get is-active escrow) err-invalid-status)
    (asserts! (> num-installments u1) err-invalid-amount)
    (asserts! (> interval-blocks u0) err-invalid-amount)
    (asserts! (is-none (map-get? installment-plans { escrow-id: escrow-id })) err-already-exists)
    
    (map-set installment-plans
      { escrow-id: escrow-id }
      {
        total-installments: num-installments,
        completed-installments: u0,
        amount-per-installment: installment-amount,
        interval-blocks: interval-blocks,
        last-payment-block: u0,
        next-payment-due: stacks-block-height,
        total-funded: u0,
        is-plan-active: true
      }
    )
    
    (ok true)
  )
)

(define-public (process-installment (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (plan (unwrap! (map-get? installment-plans { escrow-id: escrow-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get client escrow)) err-unauthorized)
    (asserts! (get is-plan-active plan) err-invalid-status)
    (asserts! (< (get completed-installments plan) (get total-installments plan)) err-invalid-status)
    (asserts! (>= stacks-block-height (get next-payment-due plan)) err-unauthorized)
    
    (let
      (
        (installment-num (+ (get completed-installments plan) u1))
        (payment-amount (get amount-per-installment plan))
      )
      (asserts! (>= (stx-get-balance tx-sender) payment-amount) err-insufficient-funds)
      
      (try! (stx-transfer? payment-amount tx-sender (as-contract tx-sender)))
      
      (map-set installment-history
        { escrow-id: escrow-id, installment-number: installment-num }
        {
          amount: payment-amount,
          paid-at: stacks-block-height,
          funded-by: tx-sender
        }
      )
      
      (map-set installment-plans
        { escrow-id: escrow-id }
        (merge plan {
          completed-installments: installment-num,
          last-payment-block: stacks-block-height,
          next-payment-due: (+ stacks-block-height (get interval-blocks plan)),
          total-funded: (+ (get total-funded plan) payment-amount),
          is-plan-active: (< installment-num (get total-installments plan))
        })
      )
      
      (ok payment-amount)
    )
  )
)

(define-read-only (get-installment-status (escrow-id uint))
  (map-get? installment-plans { escrow-id: escrow-id })
)

(define-read-only (get-installment-payment (escrow-id uint) (installment-number uint))
  (map-get? installment-history { escrow-id: escrow-id, installment-number: installment-number })
)

(define-map multi-sig-config
  { escrow-id: uint }
  {
    required-approvals: uint,
    approval-threshold-amount: uint,
    is-enabled: bool
  }
)

(define-map approvers
  { escrow-id: uint, approver: principal }
  { is-active: bool, added-at: uint }
)

(define-map task-approvals
  { escrow-id: uint, task-id: uint, approver: principal }
  { approved: bool, approved-at: uint }
)

(define-public (enable-multi-sig (escrow-id uint) (required-approvals uint) (threshold-amount uint) (approver-list (list 10 principal)))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get client escrow)) err-unauthorized)
    (asserts! (get is-active escrow) err-invalid-status)
    (asserts! (> required-approvals u0) err-invalid-amount)
    (asserts! (<= required-approvals u10) err-invalid-amount)
    (asserts! (>= threshold-amount u0) err-invalid-amount)
    
    (map-set multi-sig-config
      { escrow-id: escrow-id }
      {
        required-approvals: required-approvals,
        approval-threshold-amount: threshold-amount,
        is-enabled: true
      }
    )
    
    (fold add-approver-to-list approver-list escrow-id)
    (ok true)
  )
)

(define-private (add-approver-to-list (approver principal) (escrow-id uint))
  (begin
    (map-set approvers
      { escrow-id: escrow-id, approver: approver }
      { is-active: true, added-at: stacks-block-height }
    )
    escrow-id
  )
)

(define-public (approve-task-multi-sig (escrow-id uint) (task-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) err-not-found))
      (task (unwrap! (map-get? task-submissions { escrow-id: escrow-id, task-id: task-id }) err-not-found))
      (approver-status (unwrap! (map-get? approvers { escrow-id: escrow-id, approver: tx-sender }) err-unauthorized))
    )
    (asserts! (get is-active approver-status) err-unauthorized)
    (asserts! (not (get is-verified task)) err-already-verified)
    (asserts! (not (get is-disputed task)) err-invalid-status)
    
    (map-set task-approvals
      { escrow-id: escrow-id, task-id: task-id, approver: tx-sender }
      { approved: true, approved-at: stacks-block-height }
    )
    
    (ok true)
  )
)

(define-read-only (get-multi-sig-config (escrow-id uint))
  (map-get? multi-sig-config { escrow-id: escrow-id })
)

(define-read-only (check-approver-status (escrow-id uint) (approver principal))
  (map-get? approvers { escrow-id: escrow-id, approver: approver })
)

(define-read-only (get-task-approval (escrow-id uint) (task-id uint) (approver principal))
  (map-get? task-approvals { escrow-id: escrow-id, task-id: task-id, approver: approver })
)