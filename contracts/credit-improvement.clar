;; Credit Score Improvement Tracking Platform
;; Personal finance platform with debt management, payment history, and credit utilization tracking

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-USER-NOT-FOUND (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-DEBT-NOT-FOUND (err u103))
(define-constant ERR-INVALID-SCORE (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))

;; Data variables
(define-data-var platform-admin principal tx-sender)
(define-data-var next-debt-id uint u1)

;; User profile structure
(define-map user-profiles 
  principal 
  {
    credit-score: uint,
    total-debt: uint,
    credit-utilization: uint,
    payment-history-score: uint,
    created-at: uint,
    last-updated: uint
  }
)

;; Debt tracking structure
(define-map user-debts
  { user: principal, debt-id: uint }
  {
    creditor: (string-ascii 50),
    original-amount: uint,
    current-balance: uint,
    minimum-payment: uint,
    interest-rate: uint,
    due-date: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

;; Payment history tracking
(define-map payment-history
  { user: principal, payment-id: uint }
  {
    debt-id: uint,
    amount: uint,
    payment-date: uint,
    on-time: bool,
    payment-type: (string-ascii 20)
  }
)

;; Credit utilization tracking
(define-map credit-cards
  { user: principal, card-id: uint }
  {
    card-name: (string-ascii 50),
    credit-limit: uint,
    current-balance: uint,
    minimum-payment: uint,
    due-date: uint,
    apr: uint
  }
)

;; Educational milestones
(define-map education-progress
  { user: principal, milestone-id: uint }
  {
    topic: (string-ascii 100),
    completed: bool,
    completion-date: uint,
    score-improvement: uint
  }
)

;; User debt ID tracking
(define-map user-debt-counts principal uint)
(define-map user-payment-counts principal uint)
(define-map user-card-counts principal uint)
(define-map user-education-counts principal uint)

;; Initialize user profile
(define-public (create-user-profile (initial-score uint))
  (let
    (
      (user tx-sender)
      (current-time stacks-block-height)
    )
    (asserts! (and (>= initial-score u300) (<= initial-score u850)) ERR-INVALID-SCORE)
    (asserts! (is-none (map-get? user-profiles user)) ERR-ALREADY-EXISTS)
    (map-set user-profiles user {
      credit-score: initial-score,
      total-debt: u0,
      credit-utilization: u0,
      payment-history-score: u0,
      created-at: current-time,
      last-updated: current-time
    })
    (ok true)
  )
)

;; Add debt entry
(define-public (add-debt (creditor (string-ascii 50)) (amount uint) (min-payment uint) (interest-rate uint) (due-date uint))
  (let
    (
      (user tx-sender)
      (debt-id (default-to u0 (map-get? user-debt-counts user)))
      (new-debt-id (+ debt-id u1))
      (current-time stacks-block-height)
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-some (map-get? user-profiles user)) ERR-USER-NOT-FOUND)
    
    (map-set user-debts { user: user, debt-id: new-debt-id } {
      creditor: creditor,
      original-amount: amount,
      current-balance: amount,
      minimum-payment: min-payment,
      interest-rate: interest-rate,
      due-date: due-date,
      status: "active",
      created-at: current-time
    })
    
    (map-set user-debt-counts user new-debt-id)
    (update-total-debt user)
    (ok new-debt-id)
  )
)

;; Record payment
(define-public (record-payment (debt-id uint) (amount uint) (on-time bool))
  (let
    (
      (user tx-sender)
      (payment-id (+ (default-to u0 (map-get? user-payment-counts user)) u1))
      (current-time stacks-block-height)
      (debt-info (unwrap! (map-get? user-debts { user: user, debt-id: debt-id }) ERR-DEBT-NOT-FOUND))
      (new-balance (if (>= amount (get current-balance debt-info)) u0 (- (get current-balance debt-info) amount)))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-some (map-get? user-profiles user)) ERR-USER-NOT-FOUND)
    
    ;; Update debt balance
    (map-set user-debts { user: user, debt-id: debt-id }
      (merge debt-info { 
        current-balance: new-balance,
        status: (if (is-eq new-balance u0) "paid-off" "active")
      })
    )
    
    ;; Record payment history
    (map-set payment-history { user: user, payment-id: payment-id } {
      debt-id: debt-id,
      amount: amount,
      payment-date: current-time,
      on-time: on-time,
      payment-type: "debt-payment"
    })
    
    (map-set user-payment-counts user payment-id)
    (update-payment-history-score user)
    (update-total-debt user)
    (ok payment-id)
  )
)

;; Add credit card
(define-public (add-credit-card (card-name (string-ascii 50)) (credit-limit uint) (current-balance uint) (min-payment uint) (due-date uint) (apr uint))
  (let
    (
      (user tx-sender)
      (card-id (+ (default-to u0 (map-get? user-card-counts user)) u1))
    )
    (asserts! (> credit-limit u0) ERR-INVALID-AMOUNT)
    (asserts! (>= credit-limit current-balance) ERR-INVALID-AMOUNT)
    (asserts! (is-some (map-get? user-profiles user)) ERR-USER-NOT-FOUND)
    
    (map-set credit-cards { user: user, card-id: card-id } {
      card-name: card-name,
      credit-limit: credit-limit,
      current-balance: current-balance,
      minimum-payment: min-payment,
      due-date: due-date,
      apr: apr
    })
    
    (map-set user-card-counts user card-id)
    (update-credit-utilization user)
    (ok card-id)
  )
)

;; Complete educational milestone
(define-public (complete-education-milestone (topic (string-ascii 100)) (score-improvement uint))
  (let
    (
      (user tx-sender)
      (milestone-id (+ (default-to u0 (map-get? user-education-counts user)) u1))
      (current-time stacks-block-height)
    )
    (asserts! (is-some (map-get? user-profiles user)) ERR-USER-NOT-FOUND)
    
    (map-set education-progress { user: user, milestone-id: milestone-id } {
      topic: topic,
      completed: true,
      completion-date: current-time,
      score-improvement: score-improvement
    })
    
    (map-set user-education-counts user milestone-id)
    (update-credit-score user score-improvement)
    (ok milestone-id)
  )
)

;; Update total debt (private function)
(define-private (update-total-debt (user principal))
  (let
    (
      (profile (unwrap! (map-get? user-profiles user) false))
      (debt-count (default-to u0 (map-get? user-debt-counts user)))
      (total (fold calculate-total-debt (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) { user: user, total: u0, count: debt-count }))
      (current-time stacks-block-height)
    )
    (map-set user-profiles user
      (merge profile { 
        total-debt: (get total total),
        last-updated: current-time
      })
    )
    true
  )
)

;; Calculate total debt helper
(define-private (calculate-total-debt (debt-id uint) (acc { user: principal, total: uint, count: uint }))
  (if (<= debt-id (get count acc))
    (let
      (
        (debt-info (map-get? user-debts { user: (get user acc), debt-id: debt-id }))
      )
      (if (is-some debt-info)
        { user: (get user acc), total: (+ (get total acc) (get current-balance (unwrap-panic debt-info))), count: (get count acc) }
        acc
      )
    )
    acc
  )
)

;; Update credit utilization (private function)
(define-private (update-credit-utilization (user principal))
  (let
    (
      (profile (unwrap! (map-get? user-profiles user) false))
      (card-count (default-to u0 (map-get? user-card-counts user)))
      (utilization-data (fold calculate-utilization (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) { user: user, total-limit: u0, total-balance: u0, count: card-count }))
      (utilization-ratio (if (> (get total-limit utilization-data) u0) 
                           (/ (* (get total-balance utilization-data) u100) (get total-limit utilization-data))
                           u0))
      (current-time stacks-block-height)
    )
    (map-set user-profiles user
      (merge profile { 
        credit-utilization: utilization-ratio,
        last-updated: current-time
      })
    )
    true
  )
)

;; Calculate utilization helper
(define-private (calculate-utilization (card-id uint) (acc { user: principal, total-limit: uint, total-balance: uint, count: uint }))
  (if (<= card-id (get count acc))
    (let
      (
        (card-info (map-get? credit-cards { user: (get user acc), card-id: card-id }))
      )
      (if (is-some card-info)
        { 
          user: (get user acc), 
          total-limit: (+ (get total-limit acc) (get credit-limit (unwrap-panic card-info))), 
          total-balance: (+ (get total-balance acc) (get current-balance (unwrap-panic card-info))),
          count: (get count acc)
        }
        acc
      )
    )
    acc
  )
)

;; Update payment history score (private function)
(define-private (update-payment-history-score (user principal))
  (let
    (
      (profile (unwrap! (map-get? user-profiles user) false))
      (payment-count (default-to u0 (map-get? user-payment-counts user)))
      (score-data (fold calculate-payment-score (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) { user: user, on-time: u0, total: u0, count: payment-count }))
      (payment-score (if (> (get total score-data) u0)
                       (/ (* (get on-time score-data) u100) (get total score-data))
                       u0))
      (current-time stacks-block-height)
    )
    (map-set user-profiles user
      (merge profile { 
        payment-history-score: payment-score,
        last-updated: current-time
      })
    )
    true
  )
)

;; Calculate payment score helper
(define-private (calculate-payment-score (payment-id uint) (acc { user: principal, on-time: uint, total: uint, count: uint }))
  (if (<= payment-id (get count acc))
    (let
      (
        (payment-info (map-get? payment-history { user: (get user acc), payment-id: payment-id }))
      )
      (if (is-some payment-info)
        { 
          user: (get user acc), 
          on-time: (if (get on-time (unwrap-panic payment-info)) (+ (get on-time acc) u1) (get on-time acc)),
          total: (+ (get total acc) u1),
          count: (get count acc)
        }
        acc
      )
    )
    acc
  )
)

;; Update credit score (private function)
(define-private (update-credit-score (user principal) (improvement uint))
  (let
    (
      (profile (unwrap! (map-get? user-profiles user) false))
      (current-score (get credit-score profile))
      (new-score (if (<= (+ current-score improvement) u850) (+ current-score improvement) u850))
      (current-time stacks-block-height)
    )
    (map-set user-profiles user
      (merge profile { 
        credit-score: new-score,
        last-updated: current-time
      })
    )
    true
  )
)

;; Read-only functions
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

(define-read-only (get-user-debt (user principal) (debt-id uint))
  (map-get? user-debts { user: user, debt-id: debt-id })
)

(define-read-only (get-credit-card (user principal) (card-id uint))
  (map-get? credit-cards { user: user, card-id: card-id })
)

(define-read-only (get-payment-history (user principal) (payment-id uint))
  (map-get? payment-history { user: user, payment-id: payment-id })
)

(define-read-only (get-education-progress (user principal) (milestone-id uint))
  (map-get? education-progress { user: user, milestone-id: milestone-id })
)

(define-read-only (get-user-debt-count (user principal))
  (default-to u0 (map-get? user-debt-counts user))
)

(define-read-only (get-user-card-count (user principal))
  (default-to u0 (map-get? user-card-counts user))
)


;; title: credit-improvement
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

