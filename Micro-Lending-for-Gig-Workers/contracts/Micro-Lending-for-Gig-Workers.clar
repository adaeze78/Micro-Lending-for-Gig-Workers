;; Micro-Lending for Gig Workers Smart Contract
;; Provides short-term loans based on platform earnings history

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_FUNDS (err u101))
(define-constant ERR_LOAN_NOT_FOUND (err u102))
(define-constant ERR_LOAN_ALREADY_EXISTS (err u103))
(define-constant ERR_LOAN_OVERDUE (err u104))
(define-constant ERR_INVALID_AMOUNT (err u105))
(define-constant ERR_INSUFFICIENT_EARNINGS_HISTORY (err u106))
(define-constant ERR_LOAN_NOT_DUE (err u107))
(define-constant ERR_INVALID_PLATFORM (err u108))

;; Loan terms
(define-constant MIN_LOAN_AMOUNT u1000000) ;; 1 STX in microSTX
(define-constant MAX_LOAN_AMOUNT u100000000) ;; 100 STX in microSTX
(define-constant LOAN_TERM_BLOCKS u2016) ;; ~2 weeks (assuming 10-min blocks)
(define-constant INTEREST_RATE u5) ;; 5% interest
(define-constant MIN_EARNINGS_HISTORY u3) ;; Minimum 3 months of earnings

;; Data Variables
(define-data-var contract-balance uint u0)
(define-data-var total-loans-issued uint u0)
(define-data-var next-loan-id uint u1)

;; Data Maps
(define-map loans
  uint
  {
    borrower: principal,
    amount: uint,
    interest: uint,
    due-block: uint,
    repaid: bool,
    created-block: uint
  }
)

(define-map borrower-loans principal (list 10 uint))

(define-map gig-worker-profiles
  principal
  {
    platform: (string-ascii 20),
    total-earnings: uint,
    months-active: uint,
    average-monthly-earnings: uint,
    credit-score: uint,
    active-loans: uint
  }
)

(define-map earnings-history
  {worker: principal, month: uint}
  {earnings: uint, platform: (string-ascii 20)}
)

(define-map platform-verification
  (string-ascii 20)
  {verified: bool, oracle: principal}
)

;; Private Functions
(define-private (calculate-max-loan-amount (average-earnings uint))
  (let ((max-based-on-earnings (/ (* average-earnings u2) u1))) ;; 2x monthly average
    (if (< max-based-on-earnings MIN_LOAN_AMOUNT)
        MIN_LOAN_AMOUNT
        (if (> max-based-on-earnings MAX_LOAN_AMOUNT)
            MAX_LOAN_AMOUNT
            max-based-on-earnings))))

(define-private (calculate-interest (amount uint))
  (/ (* amount INTEREST_RATE) u100))

(define-private (is-loan-overdue (loan-id uint))
  (match (map-get? loans loan-id)
    loan (and (not (get repaid loan)) (>= block-height (get due-block loan)))
    false))

(define-private (update-credit-score (worker principal) (payment-on-time bool))
  (match (map-get? gig-worker-profiles worker)
    profile (let ((current-score (get credit-score profile))
                  (new-score (if payment-on-time
                               (+ current-score u10)
                               (if (> current-score u20) (- current-score u20) u0))))
              (map-set gig-worker-profiles worker
                (merge profile {credit-score: new-score})))
    false))

;; Public Functions

;; Initialize platform verification (only contract owner)
(define-public (add-verified-platform (platform (string-ascii 20)) (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set platform-verification platform {verified: true, oracle: oracle}))))

;; Register gig worker profile
(define-public (register-gig-worker 
  (platform (string-ascii 20))
  (total-earnings uint)
  (months-active uint))
  (let ((average-earnings (if (> months-active u0) (/ total-earnings months-active) u0)))
    (begin
      (asserts! (>= months-active MIN_EARNINGS_HISTORY) ERR_INSUFFICIENT_EARNINGS_HISTORY)
      (asserts! (is-some (map-get? platform-verification platform)) ERR_INVALID_PLATFORM)
      (ok (map-set gig-worker-profiles tx-sender
        {
          platform: platform,
          total-earnings: total-earnings,
          months-active: months-active,
          average-monthly-earnings: average-earnings,
          credit-score: u100,
          active-loans: u0
        })))))

;; Add earnings history (called by platform oracle)
(define-public (add-earnings-record 
  (worker principal)
  (month uint)
  (earnings uint)
  (platform (string-ascii 20)))
  (let ((platform-info (unwrap! (map-get? platform-verification platform) ERR_INVALID_PLATFORM)))
    (begin
      (asserts! (is-eq tx-sender (get oracle platform-info)) ERR_UNAUTHORIZED)
      (ok (map-set earnings-history {worker: worker, month: month}
        {earnings: earnings, platform: platform})))))

;; Apply for loan
(define-public (apply-for-loan (amount uint))
  (let ((worker-profile (unwrap! (map-get? gig-worker-profiles tx-sender) ERR_INSUFFICIENT_EARNINGS_HISTORY))
        (max-loan (calculate-max-loan-amount (get average-monthly-earnings worker-profile)))
        (interest (calculate-interest amount))
        (loan-id (var-get next-loan-id))
        (due-block (+ block-height LOAN_TERM_BLOCKS)))
    (begin
      (asserts! (>= amount MIN_LOAN_AMOUNT) ERR_INVALID_AMOUNT)
      (asserts! (<= amount max-loan) ERR_INVALID_AMOUNT)
      (asserts! (is-eq (get active-loans worker-profile) u0) ERR_LOAN_ALREADY_EXISTS)
      (asserts! (>= (var-get contract-balance) amount) ERR_INSUFFICIENT_FUNDS)
      
      ;; Create loan record
      (map-set loans loan-id
        {
          borrower: tx-sender,
          amount: amount,
          interest: interest,
          due-block: due-block,
          repaid: false,
          created-block: block-height
        })
      
      ;; Update borrower loans list
      (map-set borrower-loans tx-sender 
        (unwrap-panic (as-max-len? 
          (append (default-to (list) (map-get? borrower-loans tx-sender)) loan-id) 
          u10)))
      
      ;; Update worker profile
      (map-set gig-worker-profiles tx-sender
        (merge worker-profile {active-loans: u1}))
      
      ;; Update contract state
      (var-set contract-balance (- (var-get contract-balance) amount))
      (var-set total-loans-issued (+ (var-get total-loans-issued) u1))
      (var-set next-loan-id (+ loan-id u1))
      
      ;; Transfer loan amount to borrower
      (try! (stx-transfer? amount (as-contract tx-sender) tx-sender))
      (ok loan-id))))

;; Repay loan
(define-public (repay-loan (loan-id uint))
  (let ((loan (unwrap! (map-get? loans loan-id) ERR_LOAN_NOT_FOUND))
        (total-repayment (+ (get amount loan) (get interest loan)))
        (worker-profile (unwrap! (map-get? gig-worker-profiles tx-sender) ERR_LOAN_NOT_FOUND)))
    (begin
      (asserts! (is-eq (get borrower loan) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (not (get repaid loan)) ERR_LOAN_NOT_FOUND)
      
      ;; Transfer repayment to contract
      (try! (stx-transfer? total-repayment tx-sender (as-contract tx-sender)))
      
      ;; Mark loan as repaid
      (map-set loans loan-id (merge loan {repaid: true}))
      
      ;; Update worker profile
      (map-set gig-worker-profiles tx-sender
        (merge worker-profile {active-loans: u0}))
      
      ;; Update contract balance
      (var-set contract-balance (+ (var-get contract-balance) total-repayment))
      
      ;; Update credit score based on payment timing
      (update-credit-score tx-sender (not (is-loan-overdue loan-id)))
      
      (ok true))))

;; Liquidate overdue loan (callable by anyone after grace period)
(define-public (liquidate-overdue-loan (loan-id uint))
  (let ((loan (unwrap! (map-get? loans loan-id) ERR_LOAN_NOT_FOUND)))
    (begin
      (asserts! (not (get repaid loan)) ERR_LOAN_NOT_FOUND)
      (asserts! (is-loan-overdue loan-id) ERR_LOAN_NOT_DUE)
      
      ;; Update credit score for defaulted borrower
      (update-credit-score (get borrower loan) false)
      
      ;; Mark as processed (in real implementation, this would trigger collection)
      (ok true))))

;; Fund contract (only owner)
(define-public (fund-contract (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (ok true)))

;; Withdraw funds (only owner)
(define-public (withdraw-funds (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (>= (var-get contract-balance) amount) ERR_INSUFFICIENT_FUNDS)
    (try! (stx-transfer? amount (as-contract tx-sender) tx-sender))
    (var-set contract-balance (- (var-get contract-balance) amount))
    (ok true)))

;; Read-only functions
(define-read-only (get-loan (loan-id uint))
  (map-get? loans loan-id))

(define-read-only (get-worker-profile (worker principal))
  (map-get? gig-worker-profiles worker))

(define-read-only (get-borrower-loans (borrower principal))
  (map-get? borrower-loans borrower))

(define-read-only (get-contract-balance)
  (var-get contract-balance))

(define-read-only (get-total-loans-issued)
  (var-get total-loans-issued))

(define-read-only (calculate-loan-eligibility (worker principal))
  (match (map-get? gig-worker-profiles worker)
    profile (let ((max-loan (calculate-max-loan-amount (get average-monthly-earnings profile))))
              (some {
                max-loan-amount: max-loan,
                credit-score: (get credit-score profile),
                eligible: (and (is-eq (get active-loans profile) u0)
                              (>= (get months-active profile) MIN_EARNINGS_HISTORY))
              }))
    none))

(define-read-only (is-platform-verified (platform (string-ascii 20)))
  (match (map-get? platform-verification platform)
    info (get verified info)
    false))