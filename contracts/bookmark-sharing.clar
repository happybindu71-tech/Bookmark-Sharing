;; Digital Bookmark Sharing System
;; Core lending system with design sharing and personalization

(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_ALREADY_BORROWED (err u409))
(define-constant ERR_NOT_BORROWED (err u410))
(define-constant ERR_INVALID_DESIGN (err u400))

(define-data-var next-bookmark-id uint u1)

(define-map bookmarks
  uint
  {
    design-hash: (string-ascii 64),
    creator: principal,
    available: bool,
    borrowed-by: (optional principal),
    borrowed-at: (optional uint),
    personalization: (string-utf8 256)
  })

(define-map user-designs
  principal
  (list 10 (string-ascii 64)))

(define-public (create-bookmark (design-hash (string-ascii 64)) (personalization (string-utf8 256)))
  (let ((bookmark-id (var-get next-bookmark-id)))
    (if (> (len design-hash) u0)
      (begin
        (map-set bookmarks bookmark-id
          {
            design-hash: design-hash,
            creator: tx-sender,
            available: true,
            borrowed-by: none,
            borrowed-at: none,
            personalization: personalization
          })
        (var-set next-bookmark-id (+ bookmark-id u1))
        (ok bookmark-id))
      ERR_INVALID_DESIGN)))

(define-public (borrow-bookmark (bookmark-id uint))
  (match (map-get? bookmarks bookmark-id)
    bookmark
    (if (get available bookmark)
      (begin
        (map-set bookmarks bookmark-id
          (merge bookmark {
            available: false,
            borrowed-by: (some tx-sender),
            borrowed-at: (some stacks-block-height)
          }))
        (ok true))
      ERR_ALREADY_BORROWED)
    ERR_NOT_FOUND))

(define-public (return-bookmark (bookmark-id uint))
  (match (map-get? bookmarks bookmark-id)
    bookmark
    (match (get borrowed-by bookmark)
      borrower
      (if (is-eq borrower tx-sender)
        (begin
          (map-set bookmarks bookmark-id
            (merge bookmark {
              available: true,
              borrowed-by: none,
              borrowed-at: none
            }))
          (ok true))
        ERR_UNAUTHORIZED)
      ERR_NOT_BORROWED)
    ERR_NOT_FOUND))

(define-public (share-design (design-hash (string-ascii 64)))
  (let ((current-designs (default-to (list) (map-get? user-designs tx-sender))))
    (if (and (> (len design-hash) u0) (< (len current-designs) u10))
      (begin
        (map-set user-designs tx-sender (unwrap-panic (as-max-len? (append current-designs design-hash) u10)))
        (ok true))
      ERR_INVALID_DESIGN)))

(define-public (personalize-bookmark (bookmark-id uint) (new-personalization (string-utf8 256)))
  (match (map-get? bookmarks bookmark-id)
    bookmark
    (if (is-eq (get creator bookmark) tx-sender)
      (begin
        (map-set bookmarks bookmark-id
          (merge bookmark { personalization: new-personalization }))
        (ok true))
      ERR_UNAUTHORIZED)
    ERR_NOT_FOUND))

(define-read-only (get-bookmark (bookmark-id uint))
  (map-get? bookmarks bookmark-id))

(define-read-only (get-user-designs (user principal))
  (map-get? user-designs user))

(define-read-only (get-available-bookmarks)
  (filter is-available (map get-bookmark-with-id (generate-bookmark-list (var-get next-bookmark-id)))))

(define-private (generate-bookmark-list (max-id uint))
  (map + (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20) (list u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0)))

(define-private (get-bookmark-with-id (bookmark-id uint))
  { id: bookmark-id, data: (get-bookmark bookmark-id) })

(define-private (is-available (bookmark-entry { id: uint, data: (optional { design-hash: (string-ascii 64), creator: principal, available: bool, borrowed-by: (optional principal), borrowed-at: (optional uint), personalization: (string-utf8 256) }) }))
  (match (get data bookmark-entry)
    bookmark (get available bookmark)
    false))
