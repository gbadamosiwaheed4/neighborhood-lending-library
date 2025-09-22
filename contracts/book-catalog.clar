;; Neighborhood Lending Library Network - Book Catalog Contract
;; Comprehensive book inventory and availability management system for community lending libraries

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_INSUFFICIENT_CAPACITY (err u104))
(define-constant ERR_BOOK_UNAVAILABLE (err u105))
(define-constant ERR_INVALID_CONDITION (err u106))

;; Data Variables
(define-data-var library-counter uint u0)
(define-data-var book-counter uint u0)
(define-data-var acquisition-counter uint u0)

;; Data Maps

;; Library Registry - Community lending libraries with comprehensive details
(define-map libraries
  uint
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    operator: principal,
    capacity: uint,
    current-books: uint,
    operating-hours: (string-ascii 100),
    specializations: (string-ascii 200),
    contact-info: (string-ascii 150),
    registration-date: uint,
    is-active: bool
  }
)

;; Book Inventory - Complete book cataloging with metadata and status
(define-map books
  uint
  {
    title: (string-ascii 200),
    author: (string-ascii 150),
    isbn: (string-ascii 20),
    category: (string-ascii 50),
    subcategory: (string-ascii 50),
    language: (string-ascii 30),
    reading-level: (string-ascii 20),
    publication-year: uint,
    page-count: uint,
    library-id: uint,
    condition: (string-ascii 20),
    availability-status: (string-ascii 20),
    acquisition-date: uint,
    last-updated: uint,
    replacement-cost: uint,
    is-special-collection: bool
  }
)

;; Book Availability Tracking - Real-time availability with reservation management
(define-map book-availability
  uint
  {
    is-available: bool,
    current-borrower: (optional principal),
    due-date: (optional uint),
    reservation-queue: (list 10 principal),
    total-checkouts: uint,
    last-checkout: (optional uint),
    estimated-return: (optional uint)
  }
)

;; Category Management - Sophisticated book categorization system
(define-map categories
  (string-ascii 50)
  {
    description: (string-ascii 200),
    reading-levels: (list 10 (string-ascii 20)),
    typical-age-range: (string-ascii 30),
    is-educational: bool,
    popularity-score: uint
  }
)

;; Book Condition Assessment - Systematic condition evaluation
(define-map book-conditions
  uint
  {
    condition-score: uint,
    damage-notes: (string-ascii 300),
    maintenance-needed: bool,
    replacement-priority: uint,
    last-assessed: uint,
    assessment-history: (list 5 uint)
  }
)

;; Acquisition Management - Book donation and purchase coordination
(define-map acquisitions
  uint
  {
    book-id: uint,
    acquisition-type: (string-ascii 20),
    source: (string-ascii 100),
    cost: uint,
    donor: (optional principal),
    acquisition-date: uint,
    processing-notes: (string-ascii 200)
  }
)

;; Library Operator Authorization
(define-map library-operators
  principal
  {
    library-id: uint,
    role: (string-ascii 30),
    permissions: (list 10 (string-ascii 30)),
    authorization-date: uint
  }
)

;; Community Wishlist - Book requests from community members
(define-map wishlist-items
  uint
  {
    requested-title: (string-ascii 200),
    requested-author: (string-ascii 150),
    requester: principal,
    category: (string-ascii 50),
    priority-votes: uint,
    request-date: uint,
    acquisition-status: (string-ascii 20)
  }
)

;; Private Functions

;; Validate library operator permissions
(define-private (is-library-operator (user principal) (library-id uint))
  (match (map-get? library-operators user)
    operator (is-eq (get library-id operator) library-id)
    false
  )
)

;; Calculate condition score based on assessment criteria
(define-private (calculate-condition-score (damage-level uint) (age-factor uint))
  (let ((base-score u100))
    (- (- base-score damage-level) (/ age-factor u10))
  )
)

;; Validate book condition status
(define-private (is-valid-condition (condition (string-ascii 20)))
  (or 
    (is-eq condition "excellent")
    (or (is-eq condition "good")
        (or (is-eq condition "fair")
            (or (is-eq condition "poor")
                (is-eq condition "damaged"))))
  )
)

;; Check library capacity for new books
(define-private (has-capacity (library-id uint))
  (match (map-get? libraries library-id)
    library (< (get current-books library) (get capacity library))
    false
  )
)

;; Update library book count
(define-private (update-library-count (library-id uint) (increment bool))
  (match (map-get? libraries library-id)
    library
    (let ((new-count (if increment 
                        (+ (get current-books library) u1)
                        (- (get current-books library) u1))))
      (map-set libraries library-id
        (merge library { current-books: new-count })
      )
      (ok true)
    )
    ERR_NOT_FOUND
  )
)

;; Public Functions

;; Register New Community Library
(define-public (register-library 
    (name (string-ascii 100))
    (location (string-ascii 200))
    (capacity uint)
    (operating-hours (string-ascii 100))
    (specializations (string-ascii 200))
    (contact-info (string-ascii 150))
  )
  (let ((library-id (+ (var-get library-counter) u1)))
    (if (> (len name) u0)
      (begin
        (map-set libraries library-id {
          name: name,
          location: location,
          operator: tx-sender,
          capacity: capacity,
          current-books: u0,
          operating-hours: operating-hours,
          specializations: specializations,
          contact-info: contact-info,
          registration-date: stacks-block-height,
          is-active: true
        })
        (map-set library-operators tx-sender {
          library-id: library-id,
          role: "administrator",
          permissions: (list "manage-books" "manage-inventory" "manage-operators"),
          authorization-date: stacks-block-height
        })
        (var-set library-counter library-id)
        (ok library-id)
      )
      ERR_INVALID_INPUT
    )
  )
)

;; Add Book to Library Catalog
(define-public (add-book
    (title (string-ascii 200))
    (author (string-ascii 150))
    (isbn (string-ascii 20))
    (category (string-ascii 50))
    (subcategory (string-ascii 50))
    (language (string-ascii 30))
    (reading-level (string-ascii 20))
    (publication-year uint)
    (page-count uint)
    (library-id uint)
    (condition (string-ascii 20))
    (replacement-cost uint)
    (is-special-collection bool)
  )
  (let ((book-id (+ (var-get book-counter) u1)))
    (if (and 
          (> (len title) u0)
          (> (len author) u0)
          (is-valid-condition condition)
          (has-capacity library-id)
          (is-library-operator tx-sender library-id)
        )
      (begin
        (map-set books book-id {
          title: title,
          author: author,
          isbn: isbn,
          category: category,
          subcategory: subcategory,
          language: language,
          reading-level: reading-level,
          publication-year: publication-year,
          page-count: page-count,
          library-id: library-id,
          condition: condition,
          availability-status: "available",
          acquisition-date: stacks-block-height,
          last-updated: stacks-block-height,
          replacement-cost: replacement-cost,
          is-special-collection: is-special-collection
        })
        (map-set book-availability book-id {
          is-available: true,
          current-borrower: none,
          due-date: none,
          reservation-queue: (list),
          total-checkouts: u0,
          last-checkout: none,
          estimated-return: none
        })
        (unwrap-panic (update-library-count library-id true))
        (var-set book-counter book-id)
        (ok book-id)
      )
      (if (not (has-capacity library-id))
        ERR_INSUFFICIENT_CAPACITY
        (if (not (is-library-operator tx-sender library-id))
          ERR_UNAUTHORIZED
          ERR_INVALID_INPUT
        )
      )
    )
  )
)

;; Update Book Availability Status
(define-public (update-availability 
    (book-id uint) 
    (is-available bool)
    (current-borrower (optional principal))
    (due-date (optional uint))
  )
  (match (map-get? books book-id)
    book
    (if (is-library-operator tx-sender (get library-id book))
      (begin
        (map-set book-availability book-id {
          is-available: is-available,
          current-borrower: current-borrower,
          due-date: due-date,
          reservation-queue: (default-to (list) (get reservation-queue (map-get? book-availability book-id))),
          total-checkouts: (+ (default-to u0 (get total-checkouts (map-get? book-availability book-id))) u1),
          last-checkout: (if (not is-available) (some stacks-block-height) none),
          estimated-return: due-date
        })
        (map-set books book-id
          (merge book {
            availability-status: (if is-available "available" "checked-out"),
            last-updated: stacks-block-height
          })
        )
        (ok true)
      )
      ERR_UNAUTHORIZED
    )
    ERR_NOT_FOUND
  )
)

;; Add Book Reservation to Queue
(define-public (add-reservation (book-id uint) (requester principal))
  (match (map-get? book-availability book-id)
    availability
    (let ((current-queue (get reservation-queue availability)))
      (if (< (len current-queue) u10)
        (begin
          (map-set book-availability book-id
            (merge availability {
              reservation-queue: (unwrap-panic (as-max-len? (append current-queue requester) u10))
            })
          )
          (ok true)
        )
        ERR_INSUFFICIENT_CAPACITY
      )
    )
    ERR_NOT_FOUND
  )
)

;; Assess Book Condition
(define-public (assess-book-condition 
    (book-id uint)
    (condition-score uint)
    (damage-notes (string-ascii 300))
    (maintenance-needed bool)
    (replacement-priority uint)
  )
  (match (map-get? books book-id)
    book
    (if (is-library-operator tx-sender (get library-id book))
      (let ((current-history (default-to (list) (get assessment-history (map-get? book-conditions book-id)))))
        (map-set book-conditions book-id {
          condition-score: condition-score,
          damage-notes: damage-notes,
          maintenance-needed: maintenance-needed,
          replacement-priority: replacement-priority,
          last-assessed: stacks-block-height,
          assessment-history: (unwrap-panic (as-max-len? (append current-history condition-score) u5))
        })
        (ok true)
      )
      ERR_UNAUTHORIZED
    )
    ERR_NOT_FOUND
  )
)

;; Record Book Acquisition
(define-public (record-acquisition
    (book-id uint)
    (acquisition-type (string-ascii 20))
    (source (string-ascii 100))
    (cost uint)
    (donor (optional principal))
    (processing-notes (string-ascii 200))
  )
  (let ((acquisition-id (+ (var-get acquisition-counter) u1)))
    (match (map-get? books book-id)
      book
      (if (is-library-operator tx-sender (get library-id book))
        (begin
          (map-set acquisitions acquisition-id {
            book-id: book-id,
            acquisition-type: acquisition-type,
            source: source,
            cost: cost,
            donor: donor,
            acquisition-date: stacks-block-height,
            processing-notes: processing-notes
          })
          (var-set acquisition-counter acquisition-id)
          (ok acquisition-id)
        )
        ERR_UNAUTHORIZED
      )
      ERR_NOT_FOUND
    )
  )
)

;; Define Book Category
(define-public (define-category
    (category-name (string-ascii 50))
    (description (string-ascii 200))
    (reading-levels (list 10 (string-ascii 20)))
    (typical-age-range (string-ascii 30))
    (is-educational bool)
  )
  (if (is-eq tx-sender CONTRACT_OWNER)
    (begin
      (map-set categories category-name {
        description: description,
        reading-levels: reading-levels,
        typical-age-range: typical-age-range,
        is-educational: is-educational,
        popularity-score: u0
      })
      (ok true)
    )
    ERR_UNAUTHORIZED
  )
)

;; Add Community Wishlist Request
(define-public (add-wishlist-request
    (requested-title (string-ascii 200))
    (requested-author (string-ascii 150))
    (category (string-ascii 50))
  )
  (let ((request-id (+ (var-get book-counter) u1)))
    (if (> (len requested-title) u0)
      (begin
        (map-set wishlist-items request-id {
          requested-title: requested-title,
          requested-author: requested-author,
          requester: tx-sender,
          category: category,
          priority-votes: u1,
          request-date: stacks-block-height,
          acquisition-status: "requested"
        })
        (ok request-id)
      )
      ERR_INVALID_INPUT
    )
  )
)

;; Read-Only Functions

;; Get Library Details
(define-read-only (get-library (library-id uint))
  (map-get? libraries library-id)
)

;; Get Book Details
(define-read-only (get-book (book-id uint))
  (map-get? books book-id)
)

;; Get Book Availability
(define-read-only (get-book-availability (book-id uint))
  (map-get? book-availability book-id)
)

;; Get Book Condition Assessment
(define-read-only (get-book-condition (book-id uint))
  (map-get? book-conditions book-id)
)

;; Get Category Information
(define-read-only (get-category (category-name (string-ascii 50)))
  (map-get? categories category-name)
)

;; Get Library Statistics
(define-read-only (get-library-stats (library-id uint))
  (match (map-get? libraries library-id)
    library
    (some {
      total-capacity: (get capacity library),
      current-books: (get current-books library),
      utilization-rate: (/ (* (get current-books library) u100) (get capacity library)),
      is-active: (get is-active library)
    })
    none
  )
)

;; Check if book is available for checkout
(define-read-only (is-book-available (book-id uint))
  (match (map-get? book-availability book-id)
    availability (get is-available availability)
    false
  )
)

;; Get current system statistics
(define-read-only (get-system-stats)
  {
    total-libraries: (var-get library-counter),
    total-books: (var-get book-counter),
    total-acquisitions: (var-get acquisition-counter)
  }
)

