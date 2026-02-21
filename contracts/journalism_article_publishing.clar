;; title: journalism_article_publishing
;; version: 1.0.0
;; summary: Smart contract for Journalism Article Publishing

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-ARTICLE-ARCHIVED (err u410))

(define-data-var next-article-id uint u0)
(define-data-var platform-fee uint u100)
(define-data-var total-articles-published uint u0)

(define-map articles
  { article-id: uint }
  {
    title: (string-ascii 256),
    author: principal,
    content-hash: (buff 32),
    published-at: uint,
    status: (string-ascii 20),
    category: (string-ascii 50),
    views: uint,
    is-premium: bool,
    archived: bool
  }
)

(define-map article-metadata
  { article-id: uint }
  {
    author-reward-claimed: bool,
    total-earnings: uint,
    last-updated: uint
  }
)

(define-map author-stats
  { author: principal }
  {
    total-articles: uint,
    total-views: uint,
    total-earnings: uint,
    reputation-score: uint
  }
)

(define-map subscriber-access
  { subscriber: principal, article-id: uint }
  { access-granted: bool, accessed-at: uint }
)

(define-map article-comments
  { article-id: uint, comment-id: uint }
  {
    commenter: principal,
    comment-text: (string-ascii 512),
    created-at: uint,
    is-flagged: bool
  }
)

(define-read-only (get-article (article-id uint))
  (map-get? articles { article-id: article-id })
)

(define-read-only (get-article-metadata (article-id uint))
  (map-get? article-metadata { article-id: article-id })
)

(define-read-only (get-author-stats (author principal))
  (map-get? author-stats { author: author })
)

(define-read-only (get-next-article-id)
  (var-get next-article-id)
)

(define-read-only (get-platform-fee)
  (var-get platform-fee)
)

(define-read-only (check-subscriber-access (subscriber principal) (article-id uint))
  (map-get? subscriber-access { subscriber: subscriber, article-id: article-id })
)

(define-public (publish-article (title (string-ascii 256)) (content-hash (buff 32)) (category (string-ascii 50)) (is-premium bool))
  (let
    (
      (article-id (var-get next-article-id))
      (current-block block-height)
    )
    (if (< (len title) u5)
      ERR-INVALID-INPUT
      (begin
        (map-set articles
          { article-id: article-id }
          {
            title: title,
            author: tx-sender,
            content-hash: content-hash,
            published-at: current-block,
            status: "published",
            category: category,
            views: u0,
            is-premium: is-premium,
            archived: false
          }
        )
        (map-set article-metadata
          { article-id: article-id }
          {
            author-reward-claimed: false,
            total-earnings: u0,
            last-updated: current-block
          }
        )
        (match (map-get? author-stats { author: tx-sender })
          author-data
          (map-set author-stats
            { author: tx-sender }
            {
              total-articles: (+ (get total-articles author-data) u1),
              total-views: (get total-views author-data),
              total-earnings: (get total-earnings author-data),
              reputation-score: (get reputation-score author-data)
            }
          )
          (map-set author-stats
            { author: tx-sender }
            {
              total-articles: u1,
              total-views: u0,
              total-earnings: u0,
              reputation-score: u100
            }
          )
        )
        (var-set next-article-id (+ article-id u1))
        (var-set total-articles-published (+ (var-get total-articles-published) u1))
        (ok article-id)
      )
    )
  )
)

(define-public (record-article-view (article-id uint))
  (match (map-get? articles { article-id: article-id })
    article-data
    (if (get archived article-data)
      ERR-ARTICLE-ARCHIVED
      (begin
        (map-set articles
          { article-id: article-id }
          (merge article-data { views: (+ (get views article-data) u1) })
        )
        (let ((author (get author article-data)))
          (match (map-get? author-stats { author: author })
            author-stats-data
            (map-set author-stats
              { author: author }
              (merge author-stats-data { total-views: (+ (get total-views author-stats-data) u1) })
            )
            true
          )
        )
        (ok (+ (get views article-data) u1))
      )
    )
    ERR-NOT-FOUND
  )
)

(define-public (grant-premium-access (subscriber principal) (article-id uint))
  (match (map-get? articles { article-id: article-id })
    article-data
    (if (not (get is-premium article-data))
      ERR-INVALID-INPUT
      (begin
        (map-set subscriber-access
          { subscriber: subscriber, article-id: article-id }
          { access-granted: true, accessed-at: block-height }
        )
        (ok true)
      )
    )
    ERR-NOT-FOUND
  )
)

(define-public (archive-article (article-id uint))
  (match (map-get? articles { article-id: article-id })
    article-data
    (if (not (is-eq (get author article-data) tx-sender))
      ERR-UNAUTHORIZED
      (begin
        (map-set articles
          { article-id: article-id }
          (merge article-data { archived: true, status: "archived" })
        )
        (ok true)
      )
    )
    ERR-NOT-FOUND
  )
)

(define-public (add-article-comment (article-id uint) (comment-id uint) (comment-text (string-ascii 512)))
  (match (map-get? articles { article-id: article-id })
    article-data
    (if (get archived article-data)
      ERR-ARTICLE-ARCHIVED
      (begin
        (map-set article-comments
          { article-id: article-id, comment-id: comment-id }
          {
            commenter: tx-sender,
            comment-text: comment-text,
            created-at: block-height,
            is-flagged: false
          }
        )
        (ok true)
      )
    )
    ERR-NOT-FOUND
  )
)

(define-public (set-platform-fee (new-fee uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    ERR-UNAUTHORIZED
    (begin
      (var-set platform-fee new-fee)
      (ok true)
    )
  )
)
