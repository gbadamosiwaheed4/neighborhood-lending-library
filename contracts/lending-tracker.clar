;; Neighborhood Lending Library Network - Lending Tracker Contract
;; Transparent and efficient borrowing system with community accountability

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_NOT_FOUND (err u201))
(define-constant ERR_ALREADY_EXISTS (err u202))
(define-constant ERR_INVALID_INPUT (err u203))
(define-constant ERR_BOOK_UNAVAILABLE (err u204))
(define-constant ERR_ALREADY_BORROWED (err u205))
(define-constant ERR_NOT_BORROWED_BY_USER (err u206))
(define-constant ERR_OVERDUE_BOOKS (err u207))
(define-constant ERR_ACCOUNT_SUSPENDED (err u208))

;; Lending period constants (in blocks)
(define-constant DEFAULT_LENDING_PERIOD u1440) ;; ~10 days
(define-constant MAX_LENDING_PERIOD u2880) ;; ~20 days
(define-constant OVERDUE_GRACE_PERIOD u720) ;; ~5 days

;; Fee constants (in microSTX)
(define-constant LATE_FEE_PER_DAY u100000) ;; 0.1 STX per day
(define-constant REPLACEMENT_FEE_MULTIPLIER u2) ;; 2x replacement cost

;; Data Variables
(define-data-var borrower-counter uint u0)
(define-data-var loan-counter uint u0)
(define-data-var return-counter uint u0)

;; Data Maps

;; Borrower Registration - Community member profiles with lending history
(define-map borrowers
  principal
  {
    name: (string-ascii 100),
    contact-info: (string-ascii 150),
    registration-date: uint,
    total-borrows: uint,
    total-returns: uint,
    overdue-count: uint,
    current-books: uint,
    max-books-allowed: uint,
    account-status: (string-ascii 20),
    reliability-score: uint,
    last-activity: uint,
    reading-preferences: (list 5 (string-ascii 50))
  }
)

;; Active Loans - Current book borrowing records
(define-map active-loans
  uint
  {
    book-id: uint,
    borrower: principal,
    library-id: uint,
    checkout-date: uint,
    due-date: uint,
    renewal-count: uint,
    late-fees-accrued: uint,
    checkout-condition: (string-ascii 20),
    checkout-notes: (string-ascii 200)
  }
)

;; Loan History - Complete lending transaction records
(define-map loan-history
  uint
  {
    book-id: uint,
    borrower: principal,
    library-id: uint,
    checkout-date: uint,
    return-date: (optional uint),
    due-date: uint,
    days-overdue: uint,
    late-fees-paid: uint,
    return-condition: (optional (string-ascii 20)),
    satisfaction-rating: (optional uint)
  }
)

;; Overdue Tracking - Books past their return date
(define-map overdue-books
  uint
  {
    loan-id: uint,
    book-id: uint,
    borrower: principal,
    days-overdue: uint,
    accumulated-fees: uint,
    last-reminder-sent: uint,
    escalation-level: uint,
    resolution-status: (string-ascii 20)
  }
)

;; Reservation System - Book reservation and waitlist management
(define-map reservations
  uint
  {
    book-id: uint,
    borrower: principal,
    reservation-date: uint,
    priority-score: uint,
    notification-sent: bool,
    expiry-date: uint,
    status: (string-ascii 20)
  }
)

;; Late Fee Management - Fee tracking and payment records
(define-map late-fees
  principal
  {
    total-outstanding: uint,
    total-paid: uint,
    payment-history: (list 10 uint),
    last-payment-date: (optional uint),
    fee-waiver-count: uint
  }
)

;; Library Lending Policies - Customizable lending rules per library
(define-map library-policies
  uint
  {
    max-books-per-borrower: uint,
    default-lending-period: uint,
    max-renewals: uint,
    late-fee-rate: uint,
    grace-period: uint,
    special-collections-rules: (string-ascii 200),
    suspension-threshold: uint
  }
)

;; Borrower Rating System - Community feedback on borrower reliability
(define-map borrower-ratings
  principal
  {
    average-rating: uint,
    total-ratings: uint,
    punctuality-score: uint,
    care-rating: uint,
    community-contribution: uint,
    last-rating-update: uint
  }
)

;; Private Functions

;; Calculate due date based on library policy
(define-private (calculate-due-date (library-id uint) (checkout-date uint))
  (match (map-get? library-policies library-id)
    policy (+ checkout-date (get default-lending-period policy))
    (+ checkout-date DEFAULT_LENDING_PERIOD)
  )
)

;; Check if borrower can borrow more books
(define-private (can-borrow-more (borrower principal) (library-id uint))
  (match (map-get? borrowers borrower)
    borrower-data
    (let ((max-allowed (get max-books-allowed borrower-data))
          (current-books (get current-books borrower-data))
          (account-status (get account-status borrower-data)))
      (and 
        (< current-books max-allowed)
        (is-eq account-status "active")
      )
    )
    false
  )
)

;; Calculate late fees based on overdue days
(define-private (calculate-late-fees (days-overdue uint) (library-id uint))
  (match (map-get? library-policies library-id)
    policy 
    (* days-overdue (get late-fee-rate policy))
    (* days-overdue LATE_FEE_PER_DAY)
  )
)

;; Update borrower statistics
(define-private (update-borrower-stats (borrower principal) (increment-borrows bool) (increment-returns bool))
  (match (map-get? borrowers borrower)
    borrower-data
    (let (
        (new-borrows (if increment-borrows (+ (get total-borrows borrower-data) u1) (get total-borrows borrower-data)))
        (new-returns (if increment-returns (+ (get total-returns borrower-data) u1) (get total-returns borrower-data)))
        (new-current (if increment-borrows 
                        (+ (get current-books borrower-data) u1)
                        (if increment-returns 
                            (- (get current-books borrower-data) u1) 
                            (get current-books borrower-data))))
      )
      (map-set borrowers borrower
        (merge borrower-data {
          total-borrows: new-borrows,
          total-returns: new-returns,
          current-books: new-current,
          last-activity: stacks-block-height
        })
      )
      (ok true)
    )
    ERR_NOT_FOUND
  )
)

;; Check if book is available for borrowing
(define-private (is-book-available (book-id uint))
  ;; This would integrate with book-catalog contract
  ;; For now, we'll assume availability check
  true
)

;; Calculate reliability score based on borrowing history
(define-private (calculate-reliability-score (total-borrows uint) (overdue-count uint) (total-returns uint))
  (if (is-eq total-borrows u0)
    u100
    (let (
        (return-rate (/ (* total-returns u100) total-borrows))
        (overdue-penalty (* overdue-count u10))
      )
      (if (> return-rate overdue-penalty)
        (- return-rate overdue-penalty)
        u0
      )
    )
  )
)

;; Public Functions

;; Register New Borrower
(define-public (register-borrower
    (name (string-ascii 100))
    (contact-info (string-ascii 150))
    (reading-preferences (list 5 (string-ascii 50)))
  )
  (if (is-none (map-get? borrowers tx-sender))
    (begin
      (map-set borrowers tx-sender {
        name: name,
        contact-info: contact-info,
        registration-date: stacks-block-height,
        total-borrows: u0,
        total-returns: u0,
        overdue-count: u0,
        current-books: u0,
        max-books-allowed: u3,
        account-status: "active",
        reliability-score: u100,
        last-activity: stacks-block-height,
        reading-preferences: reading-preferences
      })
      (var-set borrower-counter (+ (var-get borrower-counter) u1))
      (ok tx-sender)
    )
    ERR_ALREADY_EXISTS
  )
)

;; Checkout Book
(define-public (checkout-book
    (book-id uint)
    (library-id uint)
    (checkout-notes (string-ascii 200))
  )
  (let ((loan-id (+ (var-get loan-counter) u1))
        (due-date (calculate-due-date library-id stacks-block-height)))
    (if (and 
          (can-borrow-more tx-sender library-id)
          (is-book-available book-id)
        )
      (begin
        (map-set active-loans loan-id {
          book-id: book-id,
          borrower: tx-sender,
          library-id: library-id,
          checkout-date: stacks-block-height,
          due-date: due-date,
          renewal-count: u0,
          late-fees-accrued: u0,
          checkout-condition: "good",
          checkout-notes: checkout-notes
        })
        (map-set loan-history loan-id {
          book-id: book-id,
          borrower: tx-sender,
          library-id: library-id,
          checkout-date: stacks-block-height,
          return-date: none,
          due-date: due-date,
          days-overdue: u0,
          late-fees-paid: u0,
          return-condition: none,
          satisfaction-rating: none
        })
        (unwrap-panic (update-borrower-stats tx-sender true false))
        (var-set loan-counter loan-id)
        (ok loan-id)
      )
      (if (not (can-borrow-more tx-sender library-id))
        ERR_ALREADY_BORROWED
        ERR_BOOK_UNAVAILABLE
      )
    )
  )
)

;; Return Book
(define-public (return-book
    (loan-id uint)
    (return-condition (string-ascii 20))
    (satisfaction-rating uint)
  )
  (match (map-get? active-loans loan-id)
    loan
    (if (is-eq (get borrower loan) tx-sender)
      (let (
          (days-overdue (if (> stacks-block-height (get due-date loan))
                           (- stacks-block-height (get due-date loan))
                           u0))
          (calculated-fees (if (> days-overdue u0)
                        (calculate-late-fees days-overdue (get library-id loan))
                        u0))
        )
        (begin
          ;; Update loan history
          (map-set loan-history loan-id
            (merge (unwrap-panic (map-get? loan-history loan-id)) {
              return-date: (some stacks-block-height),
              days-overdue: days-overdue,
              return-condition: (some return-condition),
              satisfaction-rating: (some satisfaction-rating)
            })
          )
          ;; Remove from active loans
          (map-delete active-loans loan-id)
          ;; Update borrower statistics
          (unwrap-panic (update-borrower-stats tx-sender false true))
          ;; Handle overdue if applicable
          (if (> days-overdue u0)
            (begin
              (match (map-get? borrowers tx-sender)
                borrower-data
                (map-set borrowers tx-sender
                  (merge borrower-data {
                    overdue-count: (+ (get overdue-count borrower-data) u1)
                  })
                )
                false
              )
              (match (map-get? late-fees tx-sender)
                fees
                (map-set late-fees tx-sender
                  (merge fees {
                    total-outstanding: (+ (get total-outstanding fees) calculated-fees)
                  })
                )
                (map-set late-fees tx-sender {
                  total-outstanding: calculated-fees,
                  total-paid: u0,
                  payment-history: (list),
                  last-payment-date: none,
                  fee-waiver-count: u0
                })
              )
            )
            true
          )
          (ok {
            return-processed: true,
            days-overdue: days-overdue,
            late-fees-owed: calculated-fees
          })
        )
      )
      ERR_NOT_BORROWED_BY_USER
    )
    ERR_NOT_FOUND
  )
)

;; Renew Book Loan
(define-public (renew-loan (loan-id uint))
  (match (map-get? active-loans loan-id)
    loan
    (if (is-eq (get borrower loan) tx-sender)
      (let ((max-renewals (match (map-get? library-policies (get library-id loan))
                             policy (get max-renewals policy)
                             u2))
            (current-renewals (get renewal-count loan)))
        (if (< current-renewals max-renewals)
          (let ((new-due-date (+ (get due-date loan) DEFAULT_LENDING_PERIOD)))
            (map-set active-loans loan-id
              (merge loan {
                due-date: new-due-date,
                renewal-count: (+ current-renewals u1)
              })
            )
            (ok new-due-date)
          )
          ERR_UNAUTHORIZED
        )
      )
      ERR_NOT_BORROWED_BY_USER
    )
    ERR_NOT_FOUND
  )
)

;; Reserve Book
(define-public (reserve-book (book-id uint))
  (let ((reservation-id (+ (var-get loan-counter) u1))
        (expiry-date (+ stacks-block-height u1440))) ;; 10 day expiry
    (if (is-some (map-get? borrowers tx-sender))
      (begin
        (map-set reservations reservation-id {
          book-id: book-id,
          borrower: tx-sender,
          reservation-date: stacks-block-height,
          priority-score: u1,
          notification-sent: false,
          expiry-date: expiry-date,
          status: "active"
        })
        (ok reservation-id)
      )
      ERR_UNAUTHORIZED
    )
  )
)

;; Pay Late Fees
(define-public (pay-late-fees (amount uint))
  (match (map-get? late-fees tx-sender)
    fees
    (let ((outstanding (get total-outstanding fees))
          (payment-amount (if (> amount outstanding) outstanding amount)))
      (if (> outstanding u0)
        (begin
          (map-set late-fees tx-sender
            (merge fees {
              total-outstanding: (- outstanding payment-amount),
              total-paid: (+ (get total-paid fees) payment-amount),
              payment-history: (unwrap-panic (as-max-len? 
                                 (append (get payment-history fees) payment-amount) u10)),
              last-payment-date: (some stacks-block-height)
            })
          )
          (ok payment-amount)
        )
        ERR_NOT_FOUND
      )
    )
    ERR_NOT_FOUND
  )
)

;; Set Library Lending Policy
(define-public (set-library-policy
    (library-id uint)
    (max-books-per-borrower uint)
    (default-lending-period uint)
    (max-renewals uint)
    (late-fee-rate uint)
    (grace-period uint)
    (special-collections-rules (string-ascii 200))
    (suspension-threshold uint)
  )
  ;; This would check if sender is library operator
  ;; For now, allow contract owner to set policies
  (if (is-eq tx-sender CONTRACT_OWNER)
    (begin
      (map-set library-policies library-id {
        max-books-per-borrower: max-books-per-borrower,
        default-lending-period: default-lending-period,
        max-renewals: max-renewals,
        late-fee-rate: late-fee-rate,
        grace-period: grace-period,
        special-collections-rules: special-collections-rules,
        suspension-threshold: suspension-threshold
      })
      (ok true)
    )
    ERR_UNAUTHORIZED
  )
)

;; Update Borrower Account Status
(define-public (update-account-status (borrower principal) (status (string-ascii 20)))
  (if (is-eq tx-sender CONTRACT_OWNER)
    (match (map-get? borrowers borrower)
      borrower-data
      (begin
        (map-set borrowers borrower
          (merge borrower-data {
            account-status: status,
            last-activity: stacks-block-height
          })
        )
        (ok true)
      )
      ERR_NOT_FOUND
    )
    ERR_UNAUTHORIZED
  )
)

;; Read-Only Functions

;; Get Borrower Profile
(define-read-only (get-borrower (borrower principal))
  (map-get? borrowers borrower)
)

;; Get Active Loan
(define-read-only (get-active-loan (loan-id uint))
  (map-get? active-loans loan-id)
)

;; Get Loan History
(define-read-only (get-loan-history (loan-id uint))
  (map-get? loan-history loan-id)
)

;; Get Borrower's Active Loans
(define-read-only (get-borrower-active-loans (borrower principal))
  (match (map-get? borrowers borrower)
    borrower-data (get current-books borrower-data)
    u0
  )
)

;; Get Overdue Books
(define-read-only (get-overdue-books (borrower principal))
  ;; This would return a list of overdue book IDs for the borrower
  ;; Implementation would require iteration through active loans
  (list)
)

;; Get Late Fees
(define-read-only (get-late-fees (borrower principal))
  (map-get? late-fees borrower)
)

;; Get Library Policy
(define-read-only (get-library-policy (library-id uint))
  (map-get? library-policies library-id)
)

;; Get Borrower Rating
(define-read-only (get-borrower-rating (borrower principal))
  (map-get? borrower-ratings borrower)
)

;; Get Reservation Status
(define-read-only (get-reservation (reservation-id uint))
  (map-get? reservations reservation-id)
)

;; Get System Statistics
(define-read-only (get-system-stats)
  {
    total-borrowers: (var-get borrower-counter),
    total-loans: (var-get loan-counter),
    total-returns: (var-get return-counter)
  }
)

;; Check if borrower can borrow
(define-read-only (can-borrower-checkout (borrower principal) (library-id uint))
  (can-borrow-more borrower library-id)
)

