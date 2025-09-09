;; Urban Planning Smart Contract
;; Community Development Planning Platform
;; Handles zoning applications, public input, environmental review, and project approval tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATUS (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-INPUT (err u104))

;; Data Variables
(define-data-var next-application-id uint u1)
(define-data-var next-comment-id uint u1)
(define-data-var next-review-id uint u1)

;; Application Status Types
(define-constant STATUS-SUBMITTED u1)
(define-constant STATUS-UNDER-REVIEW u2)
(define-constant STATUS-PUBLIC-COMMENT u3)
(define-constant STATUS-ENVIRONMENTAL-REVIEW u4)
(define-constant STATUS-APPROVED u5)
(define-constant STATUS-REJECTED u6)

;; Zoning Application Data Structure
(define-map zoning-applications
  { application-id: uint }
  {
    applicant: principal,
    property-address: (string-ascii 200),
    current-zone: (string-ascii 50),
    requested-zone: (string-ascii 50),
    project-description: (string-ascii 1000),
    status: uint,
    submission-date: uint,
    reviewer: (optional principal),
    approval-date: (optional uint)
  }
)

;; Public Comments
(define-map public-comments
  { comment-id: uint }
  {
    application-id: uint,
    commenter: principal,
    comment-text: (string-ascii 1000),
    sentiment: (string-ascii 20), ;; "support", "oppose", "neutral"
    timestamp: uint
  }
)

;; Environmental Reviews
(define-map environmental-reviews
  { review-id: uint }
  {
    application-id: uint,
    reviewer: principal,
    environmental-impact: (string-ascii 50), ;; "low", "medium", "high"
    review-notes: (string-ascii 1000),
    compliance-status: bool,
    review-date: uint
  }
)

;; Authorized Reviewers
(define-map authorized-reviewers
  { reviewer: principal }
  { is-active: bool }
)

;; Application Statistics
(define-map application-stats
  { application-id: uint }
  {
    total-comments: uint,
    support-comments: uint,
    oppose-comments: uint,
    neutral-comments: uint,
    environmental-reviews: uint
  }
)

;; Helper Functions

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; Check if caller is authorized reviewer
(define-private (is-authorized-reviewer (reviewer principal))
  (default-to false (get is-active (map-get? authorized-reviewers { reviewer: reviewer })))
)

;; Validate zoning type
(define-private (is-valid-zone (zone (string-ascii 50)))
  (or
    (is-eq zone "residential")
    (is-eq zone "commercial")
    (is-eq zone "industrial")
    (is-eq zone "mixed-use")
    (is-eq zone "agricultural")
    (is-eq zone "institutional")
  )
)

;; Validate sentiment
(define-private (is-valid-sentiment (sentiment (string-ascii 20)))
  (or
    (is-eq sentiment "support")
    (is-eq sentiment "oppose")
    (is-eq sentiment "neutral")
  )
)

;; Validate environmental impact
(define-private (is-valid-impact (impact (string-ascii 50)))
  (or
    (is-eq impact "low")
    (is-eq impact "medium")
    (is-eq impact "high")
  )
)

;; Public Functions

;; Submit a new zoning application
(define-public (submit-zoning-application
  (property-address (string-ascii 200))
  (current-zone (string-ascii 50))
  (requested-zone (string-ascii 50))
  (project-description (string-ascii 1000))
)
  (let (
    (application-id (var-get next-application-id))
  )
    ;; Validate zones
    (asserts! (is-valid-zone current-zone) ERR-INVALID-INPUT)
    (asserts! (is-valid-zone requested-zone) ERR-INVALID-INPUT)
    (asserts! (> (len property-address) u0) ERR-INVALID-INPUT)
    (asserts! (> (len project-description) u0) ERR-INVALID-INPUT)
    
    ;; Create application
    (map-set zoning-applications
      { application-id: application-id }
      {
        applicant: tx-sender,
        property-address: property-address,
        current-zone: current-zone,
        requested-zone: requested-zone,
        project-description: project-description,
        status: STATUS-SUBMITTED,
        submission-date: stacks-block-height,
        reviewer: none,
        approval-date: none
      }
    )
    
    ;; Initialize stats
    (map-set application-stats
      { application-id: application-id }
      {
        total-comments: u0,
        support-comments: u0,
        oppose-comments: u0,
        neutral-comments: u0,
        environmental-reviews: u0
      }
    )
    
    ;; Increment ID counter
    (var-set next-application-id (+ application-id u1))
    
    (ok application-id)
  )
)

;; Add public comment to an application
(define-public (add-public-comment
  (application-id uint)
  (comment-text (string-ascii 1000))
  (sentiment (string-ascii 20))
)
  (let (
    (comment-id (var-get next-comment-id))
    (app (map-get? zoning-applications { application-id: application-id }))
    (current-stats (default-to 
      { total-comments: u0, support-comments: u0, oppose-comments: u0, neutral-comments: u0, environmental-reviews: u0 }
      (map-get? application-stats { application-id: application-id })
    ))
  )
    ;; Validate inputs
    (asserts! (is-some app) ERR-NOT-FOUND)
    (asserts! (is-valid-sentiment sentiment) ERR-INVALID-INPUT)
    (asserts! (> (len comment-text) u0) ERR-INVALID-INPUT)
    
    ;; Add comment
    (map-set public-comments
      { comment-id: comment-id }
      {
        application-id: application-id,
        commenter: tx-sender,
        comment-text: comment-text,
        sentiment: sentiment,
        timestamp: stacks-block-height
      }
    )
    
    ;; Update stats
    (map-set application-stats
      { application-id: application-id }
      {
        total-comments: (+ (get total-comments current-stats) u1),
        support-comments: (if (is-eq sentiment "support") 
          (+ (get support-comments current-stats) u1) 
          (get support-comments current-stats)
        ),
        oppose-comments: (if (is-eq sentiment "oppose") 
          (+ (get oppose-comments current-stats) u1) 
          (get oppose-comments current-stats)
        ),
        neutral-comments: (if (is-eq sentiment "neutral") 
          (+ (get neutral-comments current-stats) u1) 
          (get neutral-comments current-stats)
        ),
        environmental-reviews: (get environmental-reviews current-stats)
      }
    )
    
    ;; Increment comment ID
    (var-set next-comment-id (+ comment-id u1))
    
    (ok comment-id)
  )
)

;; Add environmental review (authorized reviewers only)
(define-public (add-environmental-review
  (application-id uint)
  (environmental-impact (string-ascii 50))
  (review-notes (string-ascii 1000))
  (compliance-status bool)
)
  (let (
    (review-id (var-get next-review-id))
    (app (map-get? zoning-applications { application-id: application-id }))
    (current-stats (default-to 
      { total-comments: u0, support-comments: u0, oppose-comments: u0, neutral-comments: u0, environmental-reviews: u0 }
      (map-get? application-stats { application-id: application-id })
    ))
  )
    ;; Check authorization
    (asserts! (is-authorized-reviewer tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-some app) ERR-NOT-FOUND)
    (asserts! (is-valid-impact environmental-impact) ERR-INVALID-INPUT)
    (asserts! (> (len review-notes) u0) ERR-INVALID-INPUT)
    
    ;; Add review
    (map-set environmental-reviews
      { review-id: review-id }
      {
        application-id: application-id,
        reviewer: tx-sender,
        environmental-impact: environmental-impact,
        review-notes: review-notes,
        compliance-status: compliance-status,
        review-date: stacks-block-height
      }
    )
    
    ;; Update stats
    (map-set application-stats
      { application-id: application-id }
      (merge current-stats {
        environmental-reviews: (+ (get environmental-reviews current-stats) u1)
      })
    )
    
    ;; Update application status
    (map-set zoning-applications
      { application-id: application-id }
      (merge (unwrap-panic app) {
        status: STATUS-ENVIRONMENTAL-REVIEW
      })
    )
    
    ;; Increment review ID
    (var-set next-review-id (+ review-id u1))
    
    (ok review-id)
  )
)

;; Update application status (authorized reviewers only)
(define-public (update-application-status
  (application-id uint)
  (new-status uint)
)
  (let (
    (app (map-get? zoning-applications { application-id: application-id }))
  )
    ;; Check authorization
    (asserts! (is-authorized-reviewer tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-some app) ERR-NOT-FOUND)
    (asserts! (<= new-status u6) ERR-INVALID-STATUS)
    (asserts! (>= new-status u1) ERR-INVALID-STATUS)
    
    ;; Update application
    (map-set zoning-applications
      { application-id: application-id }
      (merge (unwrap-panic app) {
        status: new-status,
        reviewer: (some tx-sender),
        approval-date: (if (is-eq new-status STATUS-APPROVED) (some stacks-block-height) none)
      })
    )
    
    (ok true)
  )
)

;; Add authorized reviewer (contract owner only)
(define-public (add-authorized-reviewer (reviewer principal))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (map-set authorized-reviewers
      { reviewer: reviewer }
      { is-active: true }
    )
    (ok true)
  )
)

;; Remove authorized reviewer (contract owner only)
(define-public (remove-authorized-reviewer (reviewer principal))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (map-set authorized-reviewers
      { reviewer: reviewer }
      { is-active: false }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get application details
(define-read-only (get-application (application-id uint))
  (map-get? zoning-applications { application-id: application-id })
)

;; Get application statistics
(define-read-only (get-application-stats (application-id uint))
  (map-get? application-stats { application-id: application-id })
)

;; Get public comment
(define-read-only (get-comment (comment-id uint))
  (map-get? public-comments { comment-id: comment-id })
)

;; Get environmental review
(define-read-only (get-environmental-review (review-id uint))
  (map-get? environmental-reviews { review-id: review-id })
)

;; Check if user is authorized reviewer
(define-read-only (get-reviewer-status (reviewer principal))
  (map-get? authorized-reviewers { reviewer: reviewer })
)

;; Get next application ID
(define-read-only (get-next-application-id)
  (var-get next-application-id)
)

;; Get contract owner
(define-read-only (get-contract-owner)
  CONTRACT-OWNER
)


;; title: urban-planning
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

