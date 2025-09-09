;; Budget Contract
;; A comprehensive contract for managing organizational budgets with category allocation and expense tracking

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u402))
(define-constant ERR-INVALID-STATUS (err u403))
(define-constant ERR-INSUFFICIENT-FUNDS (err u404))
(define-constant ERR-ALREADY-EXISTS (err u405))
(define-constant ERR-INVALID-AMOUNT (err u406))
(define-constant ERR-BUDGET-EXCEEDED (err u407))
(define-constant ERR-INVALID-PERIOD (err u408))
(define-constant ERR-CATEGORY-LOCKED (err u409))
(define-constant ERR-APPROVAL-REQUIRED (err u410))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var budget-counter uint u0)
(define-data-var expense-counter uint u0)
(define-data-var allocation-counter uint u0)
(define-data-var approval-threshold uint u1000000) ;; Default approval threshold

;; Budget status constants
(define-constant BUDGET-STATUS-DRAFT u1)
(define-constant BUDGET-STATUS-ACTIVE u2)
(define-constant BUDGET-STATUS-LOCKED u3)
(define-constant BUDGET-STATUS-CLOSED u4)

;; Expense status constants
(define-constant EXPENSE-STATUS-PENDING u1)
(define-constant EXPENSE-STATUS-APPROVED u2)
(define-constant EXPENSE-STATUS-REJECTED u3)
(define-constant EXPENSE-STATUS-PAID u4)

;; Data maps
(define-map budgets
  { budget-id: uint }
  {
    name: (string-ascii 200),
    description: (string-ascii 1000),
    fiscal-year: uint,
    start-period: uint,
    end-period: uint,
    total-budget: uint,
    allocated-amount: uint,
    spent-amount: uint,
    manager: principal,
    status: uint,
    created-at: uint
  }
)

(define-map budget-categories
  { budget-id: uint, category: (string-ascii 100) }
  {
    allocated-amount: uint,
    spent-amount: uint,
    reserved-amount: uint,
    description: (string-ascii 500),
    manager: principal,
    requires-approval: bool
  }
)

(define-map expenses
  { expense-id: uint }
  {
    budget-id: uint,
    category: (string-ascii 100),
    requester: principal,
    amount: uint,
    description: (string-ascii 500),
    vendor: (string-ascii 200),
    receipt-hash: (optional (string-ascii 64)),
    status: uint,
    submitted-at: uint,
    approved-at: (optional uint),
    approved-by: (optional principal),
    paid-at: (optional uint)
  }
)

(define-map budget-approvers
  { budget-id: uint, approver: principal }
  { authorized: bool, approval-limit: uint }
)

(define-map recurring-allocations
  { allocation-id: uint }
  {
    budget-id: uint,
    category: (string-ascii 100),
    amount: uint,
    frequency: uint, ;; blocks between allocations
    last-allocated: uint,
    next-allocation: uint,
    active: bool,
    created-by: principal
  }
)

(define-map budget-transfers
  { from-budget: uint, to-budget: uint, transfer-id: uint }
  {
    from-category: (string-ascii 100),
    to-category: (string-ascii 100),
    amount: uint,
    reason: (string-ascii 500),
    transferred-at: uint,
    authorized-by: principal
  }
)

;; Authorization functions
(define-read-only (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-read-only (is-budget-manager (budget-id uint))
  (match (map-get? budgets { budget-id: budget-id })
    budget (is-eq tx-sender (get manager budget))
    false
  )
)

(define-read-only (is-category-manager (budget-id uint) (category (string-ascii 100)))
  (match (map-get? budget-categories { budget-id: budget-id, category: category })
    cat-info (is-eq tx-sender (get manager cat-info))
    false
  )
)

(define-read-only (is-authorized-approver (budget-id uint))
  (default-to false (get authorized (map-get? budget-approvers { budget-id: budget-id, approver: tx-sender })))
)

;; Budget management functions
(define-public (create-budget
  (name (string-ascii 200))
  (description (string-ascii 1000))
  (fiscal-year uint)
  (start-period uint)
  (end-period uint)
  (total-budget uint))
  (let ((budget-id (+ (var-get budget-counter) u1)))
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> total-budget u0) ERR-INVALID-AMOUNT)
    (asserts! (< start-period end-period) ERR-INVALID-PERIOD)
    (asserts! (> end-period stacks-block-height) ERR-INVALID-PERIOD)
    
    (map-set budgets
      { budget-id: budget-id }
      {
        name: name,
        description: description,
        fiscal-year: fiscal-year,
        start-period: start-period,
        end-period: end-period,
        total-budget: total-budget,
        allocated-amount: u0,
        spent-amount: u0,
        manager: tx-sender,
        status: BUDGET-STATUS-DRAFT,
        created-at: stacks-block-height
      }
    )
    
    ;; Add budget manager as approver with full limit
    (map-set budget-approvers
      { budget-id: budget-id, approver: tx-sender }
      { authorized: true, approval-limit: total-budget }
    )
    
    (var-set budget-counter budget-id)
    (print { event: "budget-created", budget-id: budget-id, total-budget: total-budget })
    (ok budget-id)
  )
)

(define-public (allocate-budget-to-category
  (budget-id uint)
  (category (string-ascii 100))
  (amount uint)
  (description (string-ascii 500))
  (category-manager principal)
  (requires-approval bool))
  (match (map-get? budgets { budget-id: budget-id })
    budget (begin
      (asserts! (is-budget-manager budget-id) ERR-UNAUTHORIZED)
      (asserts! (is-eq (get status budget) BUDGET-STATUS-DRAFT) ERR-INVALID-STATUS)
      (asserts! (> amount u0) ERR-INVALID-AMOUNT)
      (asserts! (<= (+ (get allocated-amount budget) amount) (get total-budget budget)) ERR-INSUFFICIENT-FUNDS)
      (asserts! (is-none (map-get? budget-categories { budget-id: budget-id, category: category })) ERR-ALREADY-EXISTS)
      
      ;; Create category allocation
      (map-set budget-categories
        { budget-id: budget-id, category: category }
        {
          allocated-amount: amount,
          spent-amount: u0,
          reserved-amount: u0,
          description: description,
          manager: category-manager,
          requires-approval: requires-approval
        }
      )
      
      ;; Update budget allocated amount
      (map-set budgets
        { budget-id: budget-id }
        (merge budget { allocated-amount: (+ (get allocated-amount budget) amount) })
      )
      
      (print { event: "budget-category-allocated", budget-id: budget-id, category: category, amount: amount })
      (ok true)
    )
    ERR-NOT-FOUND
  )
)

(define-public (submit-expense
  (budget-id uint)
  (category (string-ascii 100))
  (amount uint)
  (description (string-ascii 500))
  (vendor (string-ascii 200))
  (receipt-hash (optional (string-ascii 64))))
  (let ((expense-id (+ (var-get expense-counter) u1)))
    (match (map-get? budgets { budget-id: budget-id })
      budget
      (match (map-get? budget-categories { budget-id: budget-id, category: category })
        cat-info (begin
          (asserts! (is-eq (get status budget) BUDGET-STATUS-ACTIVE) ERR-INVALID-STATUS)
          (asserts! (> amount u0) ERR-INVALID-AMOUNT)
          (asserts! (<= amount (- (get allocated-amount cat-info) (get spent-amount cat-info) (get reserved-amount cat-info))) ERR-BUDGET-EXCEEDED)
          
          ;; Create expense record
          (map-set expenses
            { expense-id: expense-id }
            {
              budget-id: budget-id,
              category: category,
              requester: tx-sender,
              amount: amount,
              description: description,
              vendor: vendor,
              receipt-hash: receipt-hash,
              status: EXPENSE-STATUS-PENDING,
              submitted-at: stacks-block-height,
              approved-at: none,
              approved-by: none,
              paid-at: none
            }
          )
          
          ;; Reserve the amount in the category
          (map-set budget-categories
            { budget-id: budget-id, category: category }
            (merge cat-info { reserved-amount: (+ (get reserved-amount cat-info) amount) })
          )
          
          (var-set expense-counter expense-id)
          (print { event: "expense-submitted", expense-id: expense-id, amount: amount })
          (ok expense-id)
        )
        ERR-NOT-FOUND
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (approve-expense (expense-id uint) (approve bool))
  (match (map-get? expenses { expense-id: expense-id })
    expense
    (match (map-get? budget-categories { budget-id: (get budget-id expense), category: (get category expense) })
      cat-info (begin
        (asserts! (or (is-budget-manager (get budget-id expense))
                     (is-category-manager (get budget-id expense) (get category expense))
                     (is-authorized-approver (get budget-id expense))) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status expense) EXPENSE-STATUS-PENDING) ERR-INVALID-STATUS)
        
        (if approve
          (begin
            ;; Approve expense
            (map-set expenses
              { expense-id: expense-id }
              (merge expense {
                status: EXPENSE-STATUS-APPROVED,
                approved-at: (some stacks-block-height),
                approved-by: (some tx-sender)
              })
            )
            
            (print { event: "expense-approved", expense-id: expense-id })
          )
          (begin
            ;; Reject expense and unreserve funds
            (map-set expenses
              { expense-id: expense-id }
              (merge expense {
                status: EXPENSE-STATUS-REJECTED,
                approved-at: (some stacks-block-height),
                approved-by: (some tx-sender)
              })
            )
            
            (map-set budget-categories
              { budget-id: (get budget-id expense), category: (get category expense) }
              (merge cat-info { reserved-amount: (- (get reserved-amount cat-info) (get amount expense)) })
            )
            
            (print { event: "expense-rejected", expense-id: expense-id })
          )
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
    ERR-NOT-FOUND
  )
)

(define-public (pay-expense (expense-id uint))
  (match (map-get? expenses { expense-id: expense-id })
    expense
    (match (map-get? budgets { budget-id: (get budget-id expense) })
      budget
      (match (map-get? budget-categories { budget-id: (get budget-id expense), category: (get category expense) })
        cat-info (begin
          (asserts! (is-budget-manager (get budget-id expense)) ERR-UNAUTHORIZED)
          (asserts! (is-eq (get status expense) EXPENSE-STATUS-APPROVED) ERR-INVALID-STATUS)
          
          ;; Mark expense as paid
          (map-set expenses
            { expense-id: expense-id }
            (merge expense {
              status: EXPENSE-STATUS-PAID,
              paid-at: (some stacks-block-height)
            })
          )
          
          ;; Update category spent amount and unreserve
          (map-set budget-categories
            { budget-id: (get budget-id expense), category: (get category expense) }
            (merge cat-info {
              spent-amount: (+ (get spent-amount cat-info) (get amount expense)),
              reserved-amount: (- (get reserved-amount cat-info) (get amount expense))
            })
          )
          
          ;; Update budget spent amount
          (map-set budgets
            { budget-id: (get budget-id expense) }
            (merge budget { spent-amount: (+ (get spent-amount budget) (get amount expense)) })
          )
          
          (print { event: "expense-paid", expense-id: expense-id, amount: (get amount expense) })
          (ok true)
        )
        ERR-NOT-FOUND
      )
      ERR-NOT-FOUND
    )
    ERR-NOT-FOUND
  )
)

(define-public (create-recurring-allocation
  (budget-id uint)
  (category (string-ascii 100))
  (amount uint)
  (frequency uint))
  (let ((allocation-id (+ (var-get allocation-counter) u1)))
    (begin
      (asserts! (is-budget-manager budget-id) ERR-UNAUTHORIZED)
      (asserts! (> amount u0) ERR-INVALID-AMOUNT)
      (asserts! (> frequency u0) ERR-INVALID-AMOUNT)
      (asserts! (is-some (map-get? budget-categories { budget-id: budget-id, category: category })) ERR-NOT-FOUND)
      
      (map-set recurring-allocations
        { allocation-id: allocation-id }
        {
          budget-id: budget-id,
          category: category,
          amount: amount,
          frequency: frequency,
          last-allocated: stacks-block-height,
          next-allocation: (+ stacks-block-height frequency),
          active: true,
          created-by: tx-sender
        }
      )
      
      (var-set allocation-counter allocation-id)
      (print { event: "recurring-allocation-created", allocation-id: allocation-id })
      (ok allocation-id)
    )
  )
)

(define-public (transfer-budget
  (from-budget uint)
  (to-budget uint)
  (from-category (string-ascii 100))
  (to-category (string-ascii 100))
  (amount uint)
  (reason (string-ascii 500)))
  (match (map-get? budget-categories { budget-id: from-budget, category: from-category })
    from-cat
    (match (map-get? budget-categories { budget-id: to-budget, category: to-category })
      to-cat (begin
        (asserts! (or (is-budget-manager from-budget) (is-budget-manager to-budget)) ERR-UNAUTHORIZED)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (<= amount (- (get allocated-amount from-cat) (get spent-amount from-cat) (get reserved-amount from-cat))) ERR-INSUFFICIENT-FUNDS)
        
        ;; Transfer funds between categories
        (map-set budget-categories
          { budget-id: from-budget, category: from-category }
          (merge from-cat { allocated-amount: (- (get allocated-amount from-cat) amount) })
        )
        
        (map-set budget-categories
          { budget-id: to-budget, category: to-category }
          (merge to-cat { allocated-amount: (+ (get allocated-amount to-cat) amount) })
        )
        
        ;; Record transfer
        (map-set budget-transfers
          { from-budget: from-budget, to-budget: to-budget, transfer-id: u1 }
          {
            from-category: from-category,
            to-category: to-category,
            amount: amount,
            reason: reason,
            transferred-at: stacks-block-height,
            authorized-by: tx-sender
          }
        )
        
        (print { event: "budget-transferred", from-budget: from-budget, to-budget: to-budget, amount: amount })
        (ok true)
      )
      ERR-NOT-FOUND
    )
    ERR-NOT-FOUND
  )
)

;; Administrative functions
(define-public (activate-budget (budget-id uint))
  (match (map-get? budgets { budget-id: budget-id })
    budget (begin
      (asserts! (is-budget-manager budget-id) ERR-UNAUTHORIZED)
      (asserts! (is-eq (get status budget) BUDGET-STATUS-DRAFT) ERR-INVALID-STATUS)
      (asserts! (>= stacks-block-height (get start-period budget)) ERR-INVALID-PERIOD)
      
      (map-set budgets
        { budget-id: budget-id }
        (merge budget { status: BUDGET-STATUS-ACTIVE })
      )
      
      (print { event: "budget-activated", budget-id: budget-id })
      (ok true)
    )
    ERR-NOT-FOUND
  )
)

(define-public (add-budget-approver
  (budget-id uint)
  (approver principal)
  (approval-limit uint))
  (begin
    (asserts! (is-budget-manager budget-id) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? budgets { budget-id: budget-id })) ERR-NOT-FOUND)
    
    (map-set budget-approvers
      { budget-id: budget-id, approver: approver }
      { authorized: true, approval-limit: approval-limit }
    )
    
    (print { event: "budget-approver-added", budget-id: budget-id, approver: approver })
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-budget (budget-id uint))
  (map-get? budgets { budget-id: budget-id })
)

(define-read-only (get-budget-category (budget-id uint) (category (string-ascii 100)))
  (map-get? budget-categories { budget-id: budget-id, category: category })
)

(define-read-only (get-expense (expense-id uint))
  (map-get? expenses { expense-id: expense-id })
)

(define-read-only (get-budget-utilization (budget-id uint))
  (match (map-get? budgets { budget-id: budget-id })
    budget (some {
      total-budget: (get total-budget budget),
      allocated-amount: (get allocated-amount budget),
      spent-amount: (get spent-amount budget),
      remaining-budget: (- (get total-budget budget) (get allocated-amount budget)),
      utilization-rate: (if (> (get total-budget budget) u0)
        (/ (* (get spent-amount budget) u100) (get total-budget budget))
        u0),
      allocation-rate: (if (> (get total-budget budget) u0)
        (/ (* (get allocated-amount budget) u100) (get total-budget budget))
        u0)
    })
    none
  )
)

(define-read-only (get-category-balance (budget-id uint) (category (string-ascii 100)))
  (match (map-get? budget-categories { budget-id: budget-id, category: category })
    cat-info (some {
      allocated: (get allocated-amount cat-info),
      spent: (get spent-amount cat-info),
      reserved: (get reserved-amount cat-info),
      available: (- (get allocated-amount cat-info) (get spent-amount cat-info) (get reserved-amount cat-info))
    })
    none
  )
)

(define-read-only (can-spend (budget-id uint) (category (string-ascii 100)) (amount uint))
  (match (map-get? budget-categories { budget-id: budget-id, category: category })
    cat-info (<=  amount (- (get allocated-amount cat-info) (get spent-amount cat-info) (get reserved-amount cat-info)))
    false
  )
)

(define-read-only (get-contract-stats)
  {
    total-budgets: (var-get budget-counter),
    total-expenses: (var-get expense-counter),
    total-allocations: (var-get allocation-counter),
    approval-threshold: (var-get approval-threshold)
  }
)
