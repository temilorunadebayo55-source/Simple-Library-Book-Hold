;; contracts/book-registry.clar
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))

(define-data-var contract-owner principal tx-sender)

(define-map books
  { book-id: uint }
  { title: (string-ascii 100), copies: uint, available: uint }
)

(define-map book-titles
  { title: (string-ascii 100) }
  { book-id: uint }
)

(define-data-var next-book-id uint u1)

(define-read-only (get-book (book-id uint))
  (map-get? books { book-id: book-id })
)

(define-read-only (get-book-by-title (title (string-ascii 100)))
  (match (map-get? book-titles { title: title })
    book-entry (get-book (get book-id book-entry))
    none
  )
)

(define-public (add-book (title (string-ascii 100)) (copies uint))
  (let ((book-id (var-get next-book-id)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? book-titles { title: title })) ERR-ALREADY-EXISTS)
    (map-set books { book-id: book-id } { title: title, copies: copies, available: copies })
    (map-set book-titles { title: title } { book-id: book-id })
    (var-set next-book-id (+ book-id u1))
    (ok book-id)
  )
)

(define-public (update-availability (book-id uint) (available uint))
  (match (map-get? books { book-id: book-id })
    book (begin
      (map-set books { book-id: book-id } (merge book { available: available }))
      (ok true)
    )
    ERR-NOT-FOUND
  )
)

;; contracts/hold-system.clar
(define-constant ERR-HOLD-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-ON-HOLD (err u202))
(define-constant ERR-NO-COPIES (err u203))

(define-data-var next-hold-id uint u1)
(define-constant BLOCKS-PER-DAY u144)
(define-constant DEFAULT-LOAN-PERIOD u1008)

(define-map holds
  { hold-id: uint }
  {
    user: principal,
    book-id: uint,
    requested-at: uint,
    position: uint,
    status: (string-ascii 20)
  }
)

(define-map user-book-holds
  { user: principal, book-id: uint }
  { hold-id: uint }
)

(define-map book-hold-queue
  { book-id: uint }
  { total-holds: uint, active-holds: uint }
)

(define-read-only (get-hold (hold-id uint))
  (map-get? holds { hold-id: hold-id })
)

(define-read-only (get-user-hold (user principal) (book-id uint))
  (match (map-get? user-book-holds { user: user, book-id: book-id })
    entry (get-hold (get hold-id entry))
    none
  )
)

(define-read-only (estimate-wait-time (book-id uint))
  (let (
    (queue-info (default-to { total-holds: u0, active-holds: u0 }
                           (map-get? book-hold-queue { book-id: book-id })))
  )
    (let (
      (active-holds (get active-holds queue-info))
    )
      (* active-holds DEFAULT-LOAN-PERIOD)
    )
  )
)

(define-public (request-hold (book-id uint))
  (let (
    (hold-id (var-get next-hold-id))
    (current-block stacks-block-height)
    (existing-hold (get-user-hold tx-sender book-id))
  )
    (asserts! (is-none existing-hold) ERR-ALREADY-ON-HOLD)

    (let (
      (queue-info (default-to { total-holds: u0, active-holds: u0 }
                             (map-get? book-hold-queue { book-id: book-id })))
      (new-position (+ (get active-holds queue-info) u1))
    )
      (map-set holds { hold-id: hold-id } {
        user: tx-sender,
        book-id: book-id,
        requested-at: current-block,
        position: new-position,
        status: "waiting"
      })

      (map-set user-book-holds { user: tx-sender, book-id: book-id } { hold-id: hold-id })
      (map-set book-hold-queue { book-id: book-id } {
        total-holds: (+ (get total-holds queue-info) u1),
        active-holds: (+ (get active-holds queue-info) u1)
      })

      (var-set next-hold-id (+ hold-id u1))
      (ok hold-id)
    )
  )
)

(define-public (fulfill-hold (hold-id uint))
  (match (map-get? holds { hold-id: hold-id })
    hold (begin
      (map-set holds { hold-id: hold-id } (merge hold { status: "checked-out" }))
      (ok true)
    )
    ERR-HOLD-NOT-FOUND
  )
)
