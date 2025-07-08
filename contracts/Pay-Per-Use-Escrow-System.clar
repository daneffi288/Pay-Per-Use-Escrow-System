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
