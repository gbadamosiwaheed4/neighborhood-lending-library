;; Neighborhood Lending Library Network - Community Reviews Contract
;; Peer-driven book discovery and community engagement platform

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_NOT_FOUND (err u301))
(define-constant ERR_ALREADY_EXISTS (err u302))
(define-constant ERR_INVALID_INPUT (err u303))
(define-constant ERR_INSUFFICIENT_RATING (err u304))
(define-constant ERR_CONTENT_FLAGGED (err u305))
(define-constant ERR_REVIEW_LIMIT_EXCEEDED (err u306))
(define-constant ERR_GROUP_FULL (err u307))

;; Rating constants
(define-constant MIN_RATING u1)
(define-constant MAX_RATING u5)
(define-constant MIN_REVIEWER_SCORE u50) ;; Minimum score to be trusted reviewer
(define-constant MAX_REVIEWS_PER_USER_PER_BOOK u3)

;; Data Variables
(define-data-var review-counter uint u0)
(define-data-var reviewer-counter uint u0)
(define-data-var reading-group-counter uint u0)
(define-data-var recommendation-counter uint u0)

;; Data Maps

;; Reviewer Profiles - Community member reviewer profiles with credibility
(define-map reviewers
  principal
  {
    name: (string-ascii 100),
    registration-date: uint,
    total-reviews: uint,
    helpful-votes: uint,
    credibility-score: uint,
    expertise-areas: (list 10 (string-ascii 50)),
    verified-reader: bool,
    review-quality-score: uint,
    last-activity: uint,
    community-contribution-level: (string-ascii 20)
  }
)

;; Book Reviews - Comprehensive book reviews with ratings and feedback
(define-map book-reviews
  uint
  {
    book-id: uint,
    reviewer: principal,
    overall-rating: uint,
    content-quality: uint,
    educational-value: uint,
    community-relevance: uint,
    readability-score: uint,
    review-title: (string-ascii 150),
    review-text: (string-ascii 1000),
    review-date: uint,
    helpful-votes: uint,
    total-votes: uint,
    content-flags: uint,
    is-featured: bool,
    reading-time-estimate: uint
  }
)

;; Review Ratings - Community ratings of review helpfulness
(define-map review-ratings
  { review-id: uint, rater: principal }
  {
    helpfulness-rating: uint,
    rating-date: uint,
    feedback-comment: (optional (string-ascii 200))
  }
)

;; Book Rating Aggregations - Consolidated book ratings and statistics
(define-map book-ratings
  uint
  {
    total-reviews: uint,
    average-rating: uint,
    rating-distribution: (list 5 uint), ;; [1-star count, 2-star, 3-star, 4-star, 5-star]
    content-quality-avg: uint,
    educational-value-avg: uint,
    community-relevance-avg: uint,
    readability-avg: uint,
    last-updated: uint,
    featured-review-id: (optional uint)
  }
)

;; Reading Groups - Community book discussion groups
(define-map reading-groups
  uint
  {
    group-name: (string-ascii 100),
    organizer: principal,
    current-book-id: (optional uint),
    members: (list 20 principal),
    max-members: uint,
    meeting-schedule: (string-ascii 200),
    group-focus: (string-ascii 100),
    creation-date: uint,
    is-active: bool,
    total-books-read: uint,
    group-rating: uint
  }
)

;; Reading Group Activities - Group reading sessions and discussions
(define-map group-activities
  uint
  {
    group-id: uint,
    book-id: uint,
    activity-type: (string-ascii 30), ;; "discussion", "book-selection", "reading-session"
    activity-date: uint,
    participants: (list 20 principal),
    discussion-notes: (string-ascii 500),
    activity-rating: uint,
    organizer: principal
  }
)

;; Content Moderation - Review content flagging and moderation
(define-map content-flags
  uint
  {
    review-id: uint,
    flagger: principal,
    flag-type: (string-ascii 30), ;; "inappropriate", "spam", "off-topic", "misleading"
    flag-reason: (string-ascii 300),
    flag-date: uint,
    moderator-review: (optional principal),
    resolution-status: (string-ascii 20), ;; "pending", "resolved", "dismissed"
    resolution-date: (optional uint)
  }
)

;; Recommendation Engine - Personalized book recommendations
(define-map recommendations
  uint
  {
    user: principal,
    recommended-book-id: uint,
    recommendation-score: uint,
    reason: (string-ascii 200),
    based-on-books: (list 5 uint),
    based-on-reviewers: (list 5 principal),
    recommendation-date: uint,
    user-interaction: (optional (string-ascii 20)), ;; "viewed", "reserved", "borrowed", "dismissed"
    interaction-date: (optional uint)
  }
)

;; Book Discussion Topics - Community discussion threads for books
(define-map discussion-topics
  uint
  {
    book-id: uint,
    topic-title: (string-ascii 200),
    starter: principal,
    topic-content: (string-ascii 1000),
    responses-count: uint,
    last-activity: uint,
    is-pinned: bool,
    topic-category: (string-ascii 50)
  }
)

;; Private Functions

;; Calculate overall rating from component ratings
(define-private (calculate-overall-rating (content uint) (educational uint) (relevance uint) (readability uint))
  (/ (+ content educational relevance readability) u4)
)

;; Validate rating values
(define-private (is-valid-rating (rating uint))
  (and (>= rating MIN_RATING) (<= rating MAX_RATING))
)

;; Check if user can post review for book
(define-private (can-review-book (reviewer principal) (book-id uint))
  ;; Count existing reviews by this user for this book
  ;; For simplicity, we'll allow reviews (actual implementation would iterate)
  true
)

;; Update reviewer credibility based on helpful votes
(define-private (update-reviewer-credibility (reviewer principal))
  (match (map-get? reviewers reviewer)
    reviewer-data
    (let (
        (total-reviews (get total-reviews reviewer-data))
        (helpful-votes (get helpful-votes reviewer-data))
        (credibility (if (> total-reviews u0)
                        (/ (* helpful-votes u100) total-reviews)
                        u100))
      )
      (map-set reviewers reviewer
        (merge reviewer-data {
          credibility-score: credibility,
          review-quality-score: (if (> (+ credibility u10) u100) u100 (+ credibility u10))
        })
      )
      (ok true)
    )
    ERR_NOT_FOUND
  )
)

;; Update book rating aggregations
(define-private (update-book-ratings (book-id uint) (new-rating uint) (content uint) (educational uint) (relevance uint) (readability uint))
  (match (map-get? book-ratings book-id)
    ratings
    (let (
        (total-reviews (+ (get total-reviews ratings) u1))
        (current-avg (get average-rating ratings))
        (new-avg (/ (+ (* current-avg (- total-reviews u1)) new-rating) total-reviews))
        (current-dist (get rating-distribution ratings))
      )
      (map-set book-ratings book-id
        (merge ratings {
          total-reviews: total-reviews,
          average-rating: new-avg,
          content-quality-avg: (/ (+ (* (get content-quality-avg ratings) (- total-reviews u1)) content) total-reviews),
          educational-value-avg: (/ (+ (* (get educational-value-avg ratings) (- total-reviews u1)) educational) total-reviews),
          community-relevance-avg: (/ (+ (* (get community-relevance-avg ratings) (- total-reviews u1)) relevance) total-reviews),
          readability-avg: (/ (+ (* (get readability-avg ratings) (- total-reviews u1)) readability) total-reviews),
          last-updated: stacks-block-height
        })
      )
      (ok true)
    )
    ;; First review for this book
    (begin
      (map-set book-ratings book-id {
        total-reviews: u1,
        average-rating: new-rating,
        rating-distribution: (list u0 u0 u0 u0 u0), ;; Would update based on rating
        content-quality-avg: content,
        educational-value-avg: educational,
        community-relevance-avg: relevance,
        readability-avg: readability,
        last-updated: stacks-block-height,
        featured-review-id: none
      })
      (ok true)
    )
  )
)

;; Generate recommendation score based on user preferences and book characteristics
(define-private (calculate-recommendation-score (user principal) (book-id uint))
  ;; Simplified recommendation scoring
  ;; Real implementation would analyze user reading history, ratings, and book metadata
  u75
)

;; Public Functions

;; Register as Reviewer
(define-public (register-reviewer
    (name (string-ascii 100))
    (expertise-areas (list 10 (string-ascii 50)))
  )
  (if (is-none (map-get? reviewers tx-sender))
    (begin
      (map-set reviewers tx-sender {
        name: name,
        registration-date: stacks-block-height,
        total-reviews: u0,
        helpful-votes: u0,
        credibility-score: u100,
        expertise-areas: expertise-areas,
        verified-reader: false,
        review-quality-score: u100,
        last-activity: stacks-block-height,
        community-contribution-level: "newcomer"
      })
      (var-set reviewer-counter (+ (var-get reviewer-counter) u1))
      (ok tx-sender)
    )
    ERR_ALREADY_EXISTS
  )
)

;; Submit Book Review
(define-public (submit-review
    (book-id uint)
    (content-quality uint)
    (educational-value uint)
    (community-relevance uint)
    (readability-score uint)
    (review-title (string-ascii 150))
    (review-text (string-ascii 1000))
    (reading-time-estimate uint)
  )
  (let ((review-id (+ (var-get review-counter) u1))
        (overall-rating (calculate-overall-rating content-quality educational-value community-relevance readability-score)))
    (if (and 
          (is-some (map-get? reviewers tx-sender))
          (is-valid-rating content-quality)
          (is-valid-rating educational-value)
          (is-valid-rating community-relevance)
          (is-valid-rating readability-score)
          (can-review-book tx-sender book-id)
          (> (len review-title) u0)
          (> (len review-text) u10)
        )
      (begin
        (map-set book-reviews review-id {
          book-id: book-id,
          reviewer: tx-sender,
          overall-rating: overall-rating,
          content-quality: content-quality,
          educational-value: educational-value,
          community-relevance: community-relevance,
          readability-score: readability-score,
          review-title: review-title,
          review-text: review-text,
          review-date: stacks-block-height,
          helpful-votes: u0,
          total-votes: u0,
          content-flags: u0,
          is-featured: false,
          reading-time-estimate: reading-time-estimate
        })
        ;; Update reviewer statistics
        (match (map-get? reviewers tx-sender)
          reviewer-data
          (map-set reviewers tx-sender
            (merge reviewer-data {
              total-reviews: (+ (get total-reviews reviewer-data) u1),
              last-activity: stacks-block-height
            })
          )
          false
        )
        ;; Update book rating aggregations
        (unwrap-panic (update-book-ratings book-id overall-rating content-quality educational-value community-relevance readability-score))
        (var-set review-counter review-id)
        (ok review-id)
      )
      ERR_INVALID_INPUT
    )
  )
)

;; Rate Review Helpfulness
(define-public (rate-review-helpfulness
    (review-id uint)
    (helpfulness-rating uint)
    (feedback-comment (optional (string-ascii 200)))
  )
  (if (and 
        (is-some (map-get? book-reviews review-id))
        (>= helpfulness-rating u1)
        (<= helpfulness-rating u5)
      )
    (let ((rating-key { review-id: review-id, rater: tx-sender }))
      (if (is-none (map-get? review-ratings rating-key))
        (begin
          (map-set review-ratings rating-key {
            helpfulness-rating: helpfulness-rating,
            rating-date: stacks-block-height,
            feedback-comment: feedback-comment
          })
          ;; Update review helpful votes if rating is 4 or 5
          (if (>= helpfulness-rating u4)
            (match (map-get? book-reviews review-id)
              review
              (let (
                  (new-helpful (+ (get helpful-votes review) u1))
                  (new-total (+ (get total-votes review) u1))
                  (reviewer (get reviewer review))
                )
                (map-set book-reviews review-id
                  (merge review {
                    helpful-votes: new-helpful,
                    total-votes: new-total
                  })
                )
                ;; Update reviewer credibility
                (unwrap-panic (update-reviewer-credibility reviewer))
              )
              false
            )
            (match (map-get? book-reviews review-id)
              review
              (map-set book-reviews review-id
                (merge review {
                  total-votes: (+ (get total-votes review) u1)
                })
              )
              false
            )
          )
          (ok true)
        )
        ERR_ALREADY_EXISTS
      )
    )
    ERR_INVALID_INPUT
  )
)

;; Create Reading Group
(define-public (create-reading-group
    (group-name (string-ascii 100))
    (max-members uint)
    (meeting-schedule (string-ascii 200))
    (group-focus (string-ascii 100))
  )
  (let ((group-id (+ (var-get reading-group-counter) u1)))
    (if (and 
          (> (len group-name) u0)
          (> max-members u0)
          (<= max-members u20)
        )
      (begin
        (map-set reading-groups group-id {
          group-name: group-name,
          organizer: tx-sender,
          current-book-id: none,
          members: (list tx-sender),
          max-members: max-members,
          meeting-schedule: meeting-schedule,
          group-focus: group-focus,
          creation-date: stacks-block-height,
          is-active: true,
          total-books-read: u0,
          group-rating: u0
        })
        (var-set reading-group-counter group-id)
        (ok group-id)
      )
      ERR_INVALID_INPUT
    )
  )
)

;; Join Reading Group
(define-public (join-reading-group (group-id uint))
  (match (map-get? reading-groups group-id)
    group
    (let ((current-members (get members group))
          (max-members (get max-members group)))
      (if (and 
            (< (len current-members) max-members)
            (get is-active group)
            (is-none (index-of current-members tx-sender))
          )
        (begin
          (map-set reading-groups group-id
            (merge group {
              members: (unwrap-panic (as-max-len? (append current-members tx-sender) u20))
            })
          )
          (ok true)
        )
        (if (>= (len current-members) max-members)
          ERR_GROUP_FULL
          ERR_ALREADY_EXISTS
        )
      )
    )
    ERR_NOT_FOUND
  )
)

;; Select Book for Reading Group
(define-public (select-group-book (group-id uint) (book-id uint))
  (match (map-get? reading-groups group-id)
    group
    (if (is-eq (get organizer group) tx-sender)
      (begin
        (map-set reading-groups group-id
          (merge group {
            current-book-id: (some book-id)
          })
        )
        (ok true)
      )
      ERR_UNAUTHORIZED
    )
    ERR_NOT_FOUND
  )
)

;; Flag Review Content
(define-public (flag-review
    (review-id uint)
    (flag-type (string-ascii 30))
    (flag-reason (string-ascii 300))
  )
  (if (is-some (map-get? book-reviews review-id))
    (let ((flag-id (+ (var-get review-counter) u1)))
      (map-set content-flags flag-id {
        review-id: review-id,
        flagger: tx-sender,
        flag-type: flag-type,
        flag-reason: flag-reason,
        flag-date: stacks-block-height,
        moderator-review: none,
        resolution-status: "pending",
        resolution-date: none
      })
      ;; Increment flag count on review
      (match (map-get? book-reviews review-id)
        review
        (map-set book-reviews review-id
          (merge review {
            content-flags: (+ (get content-flags review) u1)
          })
        )
        false
      )
      (ok flag-id)
    )
    ERR_NOT_FOUND
  )
)

;; Generate Recommendations
(define-public (generate-recommendations (user principal))
  ;; Simplified recommendation generation
  ;; Real implementation would analyze user history and preferences
  (let ((rec-id (+ (var-get recommendation-counter) u1)))
    (if (is-some (map-get? reviewers user))
      (begin
        (map-set recommendations rec-id {
          user: user,
          recommended-book-id: u1, ;; Would be calculated based on algorithm
          recommendation-score: (calculate-recommendation-score user u1),
          reason: "Based on your reading preferences",
          based-on-books: (list),
          based-on-reviewers: (list),
          recommendation-date: stacks-block-height,
          user-interaction: none,
          interaction-date: none
        })
        (var-set recommendation-counter rec-id)
        (ok rec-id)
      )
      ERR_UNAUTHORIZED
    )
  )
)

;; Read-Only Functions

;; Get Reviewer Profile
(define-read-only (get-reviewer (reviewer principal))
  (map-get? reviewers reviewer)
)

;; Get Book Review
(define-read-only (get-review (review-id uint))
  (map-get? book-reviews review-id)
)

;; Get Book Rating Summary
(define-read-only (get-book-ratings (book-id uint))
  (map-get? book-ratings book-id)
)

;; Get Reading Group Details
(define-read-only (get-reading-group (group-id uint))
  (map-get? reading-groups group-id)
)

;; Get Review Rating
(define-read-only (get-review-rating (review-id uint) (rater principal))
  (map-get? review-ratings { review-id: review-id, rater: rater })
)

;; Get Content Flag
(define-read-only (get-content-flag (flag-id uint))
  (map-get? content-flags flag-id)
)

;; Get Recommendation
(define-read-only (get-recommendation (rec-id uint))
  (map-get? recommendations rec-id)
)

;; Get System Statistics
(define-read-only (get-review-stats)
  {
    total-reviews: (var-get review-counter),
    total-reviewers: (var-get reviewer-counter),
    total-reading-groups: (var-get reading-group-counter),
    total-recommendations: (var-get recommendation-counter)
  }
)

;; Check if user can review book
(define-read-only (can-user-review (reviewer principal) (book-id uint))
  (and 
    (is-some (map-get? reviewers reviewer))
    (can-review-book reviewer book-id)
  )
)

