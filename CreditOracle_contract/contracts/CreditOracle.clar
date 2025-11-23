;; title: CreditOracle
;; version: 1.0.0
;; summary: Lending protocol reputation oracle for tracking borrower creditworthiness
;; description: This contract manages borrower credit scores, repayment history,
;;              and collateral management with on-chain score updates for lending protocols

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_BORROWER_NOT_FOUND (err u101))
(define-constant ERR_INVALID_SCORE (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_LOAN_NOT_FOUND (err u104))
(define-constant ERR_ALREADY_EXISTS (err u105))
(define-constant ERR_INSUFFICIENT_COLLATERAL (err u106))

;; Credit score boundaries
(define-constant MIN_CREDIT_SCORE u300)
(define-constant MAX_CREDIT_SCORE u850)
(define-constant DEFAULT_CREDIT_SCORE u500)

;; Data Variables
(define-data-var oracle-operators (list 10 principal) (list))
(define-data-var minimum-collateral-ratio uint u150) ;; 150% collateralization

;; Data Maps

;; Borrower credit profile
(define-map borrower-profiles
    principal
    {
        credit-score: uint,
        total-borrowed: uint,
        total-repaid: uint,
        active-loans: uint,
        defaults: uint,
        last-updated: uint,
        registered-at: uint
    }
)

;; Loan tracking
(define-map loans
    {borrower: principal, loan-id: uint}
    {
        amount: uint,
        collateral: uint,
        repaid-amount: uint,
        due-date: uint,
        is-active: bool,
        defaulted: bool,
        created-at: uint
    }
)

;; Borrower loan counter
(define-map borrower-loan-count principal uint)

;; Repayment history
(define-map repayment-history
    {borrower: principal, repayment-id: uint}
    {
        loan-id: uint,
        amount: uint,
        timestamp: uint,
        on-time: bool
    }
)

;; Repayment counter per borrower
(define-map repayment-count principal uint)

;; Collateral deposits
(define-map collateral-balances principal uint)

;; Private Functions

;; Check if caller is contract owner
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER)
)

;; Check if caller is an authorized operator
(define-private (is-operator)
    (or
        (is-contract-owner)
        (is-some (index-of (var-get oracle-operators) tx-sender))
    )
)

;; Calculate new credit score based on repayment behavior
(define-private (calculate-credit-score-adjustment (on-time bool) (current-score uint))
    (if on-time
        ;; On-time payment: increase score by 5 points (max 850)
        (if (< current-score MAX_CREDIT_SCORE)
            (+ current-score u5)
            MAX_CREDIT_SCORE
        )
        ;; Late/missed payment: decrease score by 20 points (min 300)
        (if (> current-score (+ MIN_CREDIT_SCORE u20))
            (- current-score u20)
            MIN_CREDIT_SCORE
        )
    )
)

;; Calculate score penalty for defaults
(define-private (apply-default-penalty (current-score uint))
    (let ((penalty u50))
        (if (> current-score (+ MIN_CREDIT_SCORE penalty))
            (- current-score penalty)
            MIN_CREDIT_SCORE
        )
    )
)

;; Public Functions

;; Register a new borrower
(define-public (register-borrower (borrower principal))
    (begin
        (asserts! (is-operator) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? borrower-profiles borrower)) ERR_ALREADY_EXISTS)
        (ok (map-set borrower-profiles borrower {
            credit-score: DEFAULT_CREDIT_SCORE,
            total-borrowed: u0,
            total-repaid: u0,
            active-loans: u0,
            defaults: u0,
            last-updated: stacks-block-height,
            registered-at: stacks-block-height
        }))
    )
)

;; Create a new loan
(define-public (create-loan (borrower principal) (amount uint) (collateral uint) (due-date uint))
    (let
        (
            (profile (unwrap! (map-get? borrower-profiles borrower) ERR_BORROWER_NOT_FOUND))
            (loan-count (default-to u0 (map-get? borrower-loan-count borrower)))
            (required-collateral (/ (* amount (var-get minimum-collateral-ratio)) u100))
        )
        (asserts! (is-operator) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (>= collateral required-collateral) ERR_INSUFFICIENT_COLLATERAL)

        ;; Create loan record
        (map-set loans
            {borrower: borrower, loan-id: loan-count}
            {
                amount: amount,
                collateral: collateral,
                repaid-amount: u0,
                due-date: due-date,
                is-active: true,
                defaulted: false,
                created-at: stacks-block-height
            }
        )

        ;; Update borrower profile
        (map-set borrower-profiles borrower (merge profile {
            total-borrowed: (+ (get total-borrowed profile) amount),
            active-loans: (+ (get active-loans profile) u1),
            last-updated: stacks-block-height
        }))

        ;; Increment loan counter
        (map-set borrower-loan-count borrower (+ loan-count u1))

        (ok loan-count)
    )
)

;; Record a loan repayment
(define-public (record-repayment (borrower principal) (loan-id uint) (amount uint) (on-time bool))
    (let
        (
            (profile (unwrap! (map-get? borrower-profiles borrower) ERR_BORROWER_NOT_FOUND))
            (loan (unwrap! (map-get? loans {borrower: borrower, loan-id: loan-id}) ERR_LOAN_NOT_FOUND))
            (repayment-id (default-to u0 (map-get? repayment-count borrower)))
            (new-score (calculate-credit-score-adjustment on-time (get credit-score profile)))
            (new-repaid (+ (get repaid-amount loan) amount))
            (loan-fully-repaid (>= new-repaid (get amount loan)))
        )
        (asserts! (is-operator) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)

        ;; Record repayment in history
        (map-set repayment-history
            {borrower: borrower, repayment-id: repayment-id}
            {
                loan-id: loan-id,
                amount: amount,
                timestamp: stacks-block-height,
                on-time: on-time
            }
        )

        ;; Update loan status
        (map-set loans
            {borrower: borrower, loan-id: loan-id}
            (merge loan {
                repaid-amount: new-repaid,
                is-active: (not loan-fully-repaid)
            })
        )

        ;; Update borrower profile with new credit score
        (map-set borrower-profiles borrower (merge profile {
            credit-score: new-score,
            total-repaid: (+ (get total-repaid profile) amount),
            active-loans: (if loan-fully-repaid
                (if (> (get active-loans profile) u0)
                    (- (get active-loans profile) u1)
                    u0
                )
                (get active-loans profile)
            ),
            last-updated: stacks-block-height
        }))

        ;; Increment repayment counter
        (map-set repayment-count borrower (+ repayment-id u1))

        (ok {repayment-id: repayment-id, new-credit-score: new-score})
    )
)

;; Mark a loan as defaulted
(define-public (mark-loan-default (borrower principal) (loan-id uint))
    (let
        (
            (profile (unwrap! (map-get? borrower-profiles borrower) ERR_BORROWER_NOT_FOUND))
            (loan (unwrap! (map-get? loans {borrower: borrower, loan-id: loan-id}) ERR_LOAN_NOT_FOUND))
            (new-score (apply-default-penalty (get credit-score profile)))
        )
        (asserts! (is-operator) ERR_UNAUTHORIZED)
        (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)

        ;; Update loan status
        (map-set loans
            {borrower: borrower, loan-id: loan-id}
            (merge loan {
                is-active: false,
                defaulted: true
            })
        )

        ;; Update borrower profile
        (map-set borrower-profiles borrower (merge profile {
            credit-score: new-score,
            defaults: (+ (get defaults profile) u1),
            active-loans: (if (> (get active-loans profile) u0)
                (- (get active-loans profile) u1)
                u0
            ),
            last-updated: stacks-block-height
        }))

        (ok new-score)
    )
)

;; Manually update credit score (operator only)
(define-public (update-credit-score (borrower principal) (new-score uint))
    (let
        (
            (profile (unwrap! (map-get? borrower-profiles borrower) ERR_BORROWER_NOT_FOUND))
        )
        (asserts! (is-operator) ERR_UNAUTHORIZED)
        (asserts! (and (>= new-score MIN_CREDIT_SCORE) (<= new-score MAX_CREDIT_SCORE)) ERR_INVALID_SCORE)

        (ok (map-set borrower-profiles borrower (merge profile {
            credit-score: new-score,
            last-updated: stacks-block-height
        })))
    )
)

;; Deposit collateral
(define-public (deposit-collateral (amount uint))
    (let
        (
            (current-balance (default-to u0 (map-get? collateral-balances tx-sender)))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (map-set collateral-balances tx-sender (+ current-balance amount))
        (ok (+ current-balance amount))
    )
)

;; Withdraw collateral
(define-public (withdraw-collateral (amount uint))
    (let
        (
            (current-balance (default-to u0 (map-get? collateral-balances tx-sender)))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (>= current-balance amount) ERR_INSUFFICIENT_COLLATERAL)
        (map-set collateral-balances tx-sender (- current-balance amount))
        (ok (- current-balance amount))
    )
)

;; Add oracle operator
(define-public (add-operator (operator principal))
    (let
        (
            (current-operators (var-get oracle-operators))
        )
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        (asserts! (is-none (index-of current-operators operator)) ERR_ALREADY_EXISTS)
        (var-set oracle-operators (unwrap-panic (as-max-len? (append current-operators operator) u10)))
        (ok true)
    )
)

;; Update minimum collateral ratio
(define-public (set-minimum-collateral-ratio (new-ratio uint))
    (begin
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        (asserts! (>= new-ratio u100) ERR_INVALID_AMOUNT)
        (var-set minimum-collateral-ratio new-ratio)
        (ok true)
    )
)

;; Read-Only Functions

;; Get borrower profile
(define-read-only (get-borrower-profile (borrower principal))
    (map-get? borrower-profiles borrower)
)

;; Get credit score
(define-read-only (get-credit-score (borrower principal))
    (match (map-get? borrower-profiles borrower)
        profile (ok (get credit-score profile))
        ERR_BORROWER_NOT_FOUND
    )
)

;; Get loan details
(define-read-only (get-loan (borrower principal) (loan-id uint))
    (map-get? loans {borrower: borrower, loan-id: loan-id})
)

;; Get repayment details
(define-read-only (get-repayment (borrower principal) (repayment-id uint))
    (map-get? repayment-history {borrower: borrower, repayment-id: repayment-id})
)

;; Get collateral balance
(define-read-only (get-collateral-balance (borrower principal))
    (ok (default-to u0 (map-get? collateral-balances borrower)))
)

;; Get loan count for borrower
(define-read-only (get-loan-count (borrower principal))
    (ok (default-to u0 (map-get? borrower-loan-count borrower)))
)

;; Get repayment count for borrower
(define-read-only (get-repayment-count (borrower principal))
    (ok (default-to u0 (map-get? repayment-count borrower)))
)

;; Get minimum collateral ratio
(define-read-only (get-minimum-collateral-ratio)
    (ok (var-get minimum-collateral-ratio))
)

;; Check if address is an operator
(define-read-only (is-authorized-operator (address principal))
    (ok (is-some (index-of (var-get oracle-operators) address)))
)

;; Get creditworthiness assessment
(define-read-only (get-creditworthiness (borrower principal))
    (match (map-get? borrower-profiles borrower)
        profile
            (ok {
                credit-score: (get credit-score profile),
                rating: (if (>= (get credit-score profile) u750)
                    "excellent"
                    (if (>= (get credit-score profile) u650)
                        "good"
                        (if (>= (get credit-score profile) u550)
                            "fair"
                            "poor"
                        )
                    )
                ),
                total-borrowed: (get total-borrowed profile),
                total-repaid: (get total-repaid profile),
                repayment-rate: (if (> (get total-borrowed profile) u0)
                    (/ (* (get total-repaid profile) u100) (get total-borrowed profile))
                    u0
                ),
                active-loans: (get active-loans profile),
                defaults: (get defaults profile)
            })
        ERR_BORROWER_NOT_FOUND
    )
)
