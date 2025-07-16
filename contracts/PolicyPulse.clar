(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_POLICY_NOT_FOUND (err u101))
(define-constant ERR_INVALID_INPUT (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_POLICY_CLOSED (err u104))
(define-constant ERR_COMMENT_NOT_FOUND (err u105))
(define-constant ERR_INVALID_PARENT_COMMENT (err u106))
(define-constant ERR_COMMENT_DELETED (err u107))
(define-constant ERR_ALREADY_RATED (err u108))

(define-data-var policy-counter uint u0)
(define-data-var comment-counter uint u0)

(define-map policies
  { policy-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    creator: principal,
    status: (string-ascii 20),
    votes-for: uint,
    votes-against: uint,
    created-at: uint,
    updated-at: uint,
    is-active: bool
  }
)

(define-map policy-votes
  { policy-id: uint, voter: principal }
  { vote: bool, timestamp: uint }
)

(define-map policy-updates
  { policy-id: uint, update-id: uint }
  {
    content: (string-ascii 500),
    author: principal,
    timestamp: uint
  }
)

(define-map policy-update-counter
  { policy-id: uint }
  { count: uint }
)

(define-map user-profiles
  { user: principal }
  {
    username: (string-ascii 50),
    reputation: uint,
    policies-created: uint,
    votes-cast: uint
  }
)

(define-map policy-comments
  { comment-id: uint }
  {
    policy-id: uint,
    author: principal,
    content: (string-ascii 1000),
    parent-comment-id: (optional uint),
    timestamp: uint,
    upvotes: uint,
    downvotes: uint,
    is-deleted: bool,
    reply-count: uint
  }
)

(define-map comment-ratings
  { comment-id: uint, rater: principal }
  { rating: bool, timestamp: uint }
)

(define-map policy-comment-counter
  { policy-id: uint }
  { count: uint }
)

(define-public (create-policy (title (string-ascii 100)) (description (string-ascii 500)))
  (let
    (
      (policy-id (+ (var-get policy-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    (asserts! (> (len description) u0) ERR_INVALID_INPUT)
    
    (map-set policies
      { policy-id: policy-id }
      {
        title: title,
        description: description,
        creator: tx-sender,
        status: "draft",
        votes-for: u0,
        votes-against: u0,
        created-at: current-time,
        updated-at: current-time,
        is-active: true
      }
    )
    
    (map-set policy-update-counter
      { policy-id: policy-id }
      { count: u0 }
    )
    
    (map-set policy-comment-counter
      { policy-id: policy-id }
      { count: u0 }
    )
    
    (var-set policy-counter policy-id)
    (update-user-stats tx-sender u1 u0)
    (ok policy-id)
  )
)

(define-public (vote-on-policy (policy-id uint) (vote-for bool))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
      (existing-vote (map-get? policy-votes { policy-id: policy-id, voter: tx-sender }))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (get is-active policy) ERR_POLICY_CLOSED)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    
    (map-set policy-votes
      { policy-id: policy-id, voter: tx-sender }
      { vote: vote-for, timestamp: current-time }
    )
    
    (if vote-for
      (map-set policies
        { policy-id: policy-id }
        (merge policy { votes-for: (+ (get votes-for policy) u1), updated-at: current-time })
      )
      (map-set policies
        { policy-id: policy-id }
        (merge policy { votes-against: (+ (get votes-against policy) u1), updated-at: current-time })
      )
    )
    
    (update-user-stats tx-sender u0 u1)
    (ok true)
  )
)

(define-public (add-policy-update (policy-id uint) (content (string-ascii 500)))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
      (update-counter (default-to { count: u0 } (map-get? policy-update-counter { policy-id: policy-id })))
      (new-update-id (+ (get count update-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (is-eq tx-sender (get creator policy)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active policy) ERR_POLICY_CLOSED)
    (asserts! (> (len content) u0) ERR_INVALID_INPUT)
    
    (map-set policy-updates
      { policy-id: policy-id, update-id: new-update-id }
      {
        content: content,
        author: tx-sender,
        timestamp: current-time
      }
    )
    
    (map-set policy-update-counter
      { policy-id: policy-id }
      { count: new-update-id }
    )
    
    (map-set policies
      { policy-id: policy-id }
      (merge policy { updated-at: current-time })
    )
    
    (ok new-update-id)
  )
)

(define-public (update-policy-status (policy-id uint) (new-status (string-ascii 20)))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (is-eq tx-sender (get creator policy)) ERR_NOT_AUTHORIZED)
    (asserts! (> (len new-status) u0) ERR_INVALID_INPUT)
    
    (map-set policies
      { policy-id: policy-id }
      (merge policy { status: new-status, updated-at: current-time })
    )
    
    (ok true)
  )
)

(define-public (close-policy (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (is-eq tx-sender (get creator policy)) ERR_NOT_AUTHORIZED)
    
    (map-set policies
      { policy-id: policy-id }
      (merge policy { is-active: false, status: "closed", updated-at: current-time })
    )
    
    (ok true)
  )
)

(define-public (create-user-profile (username (string-ascii 50)))
  (begin
    (asserts! (> (len username) u0) ERR_INVALID_INPUT)
    (asserts! (is-none (map-get? user-profiles { user: tx-sender })) ERR_INVALID_INPUT)
    
    (map-set user-profiles
      { user: tx-sender }
      {
        username: username,
        reputation: u0,
        policies-created: u0,
        votes-cast: u0
      }
    )
    
    (ok true)
  )
)

(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-policy-vote (policy-id uint) (voter principal))
  (map-get? policy-votes { policy-id: policy-id, voter: voter })
)

(define-read-only (get-policy-update (policy-id uint) (update-id uint))
  (map-get? policy-updates { policy-id: policy-id, update-id: update-id })
)

(define-read-only (get-policy-update-count (policy-id uint))
  (default-to { count: u0 } (map-get? policy-update-counter { policy-id: policy-id }))
)

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

(define-read-only (get-total-policies)
  (var-get policy-counter)
)

(define-read-only (get-policy-vote-summary (policy-id uint))
  (match (map-get? policies { policy-id: policy-id })
    policy (ok {
      votes-for: (get votes-for policy),
      votes-against: (get votes-against policy),
      total-votes: (+ (get votes-for policy) (get votes-against policy))
    })
    ERR_POLICY_NOT_FOUND
  )
)

(define-public (add-comment (policy-id uint) (content (string-ascii 1000)) (parent-comment-id (optional uint)))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
      (comment-id (+ (var-get comment-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (comment-counter-data (default-to { count: u0 } (map-get? policy-comment-counter { policy-id: policy-id })))
    )
    (asserts! (get is-active policy) ERR_POLICY_CLOSED)
    (asserts! (> (len content) u0) ERR_INVALID_INPUT)
    
    (match parent-comment-id
      parent-id (begin
        (let ((parent-comment (unwrap! (map-get? policy-comments { comment-id: parent-id }) ERR_INVALID_PARENT_COMMENT)))
          (asserts! (is-eq (get policy-id parent-comment) policy-id) ERR_INVALID_PARENT_COMMENT)
          (asserts! (not (get is-deleted parent-comment)) ERR_COMMENT_DELETED)
          (map-set policy-comments
            { comment-id: parent-id }
            (merge parent-comment { reply-count: (+ (get reply-count parent-comment) u1) })
          )
        )
      )
      true
    )
    
    (map-set policy-comments
      { comment-id: comment-id }
      {
        policy-id: policy-id,
        author: tx-sender,
        content: content,
        parent-comment-id: parent-comment-id,
        timestamp: current-time,
        upvotes: u0,
        downvotes: u0,
        is-deleted: false,
        reply-count: u0
      }
    )
    
    (map-set policy-comment-counter
      { policy-id: policy-id }
      { count: (+ (get count comment-counter-data) u1) }
    )
    
    (var-set comment-counter comment-id)
    (ok comment-id)
  )
)

(define-public (rate-comment (comment-id uint) (upvote bool))
  (let
    (
      (comment (unwrap! (map-get? policy-comments { comment-id: comment-id }) ERR_COMMENT_NOT_FOUND))
      (existing-rating (map-get? comment-ratings { comment-id: comment-id, rater: tx-sender }))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (not (get is-deleted comment)) ERR_COMMENT_DELETED)
    (asserts! (is-none existing-rating) ERR_ALREADY_RATED)
    
    (map-set comment-ratings
      { comment-id: comment-id, rater: tx-sender }
      { rating: upvote, timestamp: current-time }
    )
    
    (if upvote
      (map-set policy-comments
        { comment-id: comment-id }
        (merge comment { upvotes: (+ (get upvotes comment) u1) })
      )
      (map-set policy-comments
        { comment-id: comment-id }
        (merge comment { downvotes: (+ (get downvotes comment) u1) })
      )
    )
    
    (ok true)
  )
)

(define-public (delete-comment (comment-id uint))
  (let
    (
      (comment (unwrap! (map-get? policy-comments { comment-id: comment-id }) ERR_COMMENT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get author comment)) ERR_NOT_AUTHORIZED)
    (asserts! (not (get is-deleted comment)) ERR_COMMENT_DELETED)
    
    (map-set policy-comments
      { comment-id: comment-id }
      (merge comment { is-deleted: true, content: "[deleted]" })
    )
    
    (ok true)
  )
)

(define-public (moderate-comment (comment-id uint) (policy-id uint))
  (let
    (
      (comment (unwrap! (map-get? policy-comments { comment-id: comment-id }) ERR_COMMENT_NOT_FOUND))
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get creator policy)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get policy-id comment) policy-id) ERR_INVALID_INPUT)
    (asserts! (not (get is-deleted comment)) ERR_COMMENT_DELETED)
    
    (map-set policy-comments
      { comment-id: comment-id }
      (merge comment { is-deleted: true, content: "[moderated]" })
    )
    
    (ok true)
  )
)

(define-read-only (get-comment (comment-id uint))
  (map-get? policy-comments { comment-id: comment-id })
)

(define-read-only (get-comment-rating (comment-id uint) (rater principal))
  (map-get? comment-ratings { comment-id: comment-id, rater: rater })
)

(define-read-only (get-policy-comment-count (policy-id uint))
  (default-to { count: u0 } (map-get? policy-comment-counter { policy-id: policy-id }))
)

(define-read-only (get-total-comments)
  (var-get comment-counter)
)

(define-read-only (get-comment-stats (comment-id uint))
  (match (map-get? policy-comments { comment-id: comment-id })
    comment (ok {
      upvotes: (get upvotes comment),
      downvotes: (get downvotes comment),
      total-ratings: (+ (get upvotes comment) (get downvotes comment)),
      reply-count: (get reply-count comment),
      score: (- (get upvotes comment) (get downvotes comment))
    })
    ERR_COMMENT_NOT_FOUND
  )
)

(define-private (update-user-stats (user principal) (policies-increment uint) (votes-increment uint))
  (let
    (
      (current-profile (default-to 
        { username: "", reputation: u0, policies-created: u0, votes-cast: u0 }
        (map-get? user-profiles { user: user })
      ))
    )
    (map-set user-profiles
      { user: user }
      {
        username: (get username current-profile),
        reputation: (+ (get reputation current-profile) policies-increment votes-increment),
        policies-created: (+ (get policies-created current-profile) policies-increment),
        votes-cast: (+ (get votes-cast current-profile) votes-increment)
      }
    )
  )
)