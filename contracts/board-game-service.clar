;; Simple Board Game Library
;; Core functionality for game checkout/return tracking with player count matching

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-borrowed (err u102))
(define-constant err-not-borrowed (err u103))
(define-constant err-unauthorized (err u104))

;; Game registry with metadata
(define-map games
  { game-id: uint }
  {
    name: (string-ascii 50),
    min-players: uint,
    max-players: uint,
    available: bool
  }
)

;; Borrowing tracker
(define-map borrowed-games
  { game-id: uint }
  {
    borrower: principal,
    borrowed-at: uint,
    due-date: uint
  }
)

;; Missing pieces reporting
(define-map missing-pieces
  { game-id: uint, reporter: principal }
  {
    description: (string-ascii 200),
    reported-at: uint,
    resolved: bool
  }
)

(define-data-var next-game-id uint u1)

;; Add new game to library
(define-public (add-game (name (string-ascii 50)) (min-players uint) (max-players uint))
  (let ((game-id (var-get next-game-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set games
      { game-id: game-id }
      {
        name: name,
        min-players: min-players,
        max-players: max-players,
        available: true
      }
    )
    (var-set next-game-id (+ game-id u1))
    (ok game-id)
  )
)

;; Borrow game with player count validation
(define-public (borrow-game (game-id uint) (player-count uint))
  (let (
    (game (unwrap! (map-get? games { game-id: game-id }) err-not-found))
    (current-height stacks-block-height)
  )
    (asserts! (get available game) err-already-borrowed)
    (asserts! (and
      (>= player-count (get min-players game))
      (<= player-count (get max-players game))
    ) (err u105))

    (map-set games
      { game-id: game-id }
      (merge game { available: false })
    )
    (map-set borrowed-games
      { game-id: game-id }
      {
        borrower: tx-sender,
        borrowed-at: current-height,
        due-date: (+ current-height u1008) ;; ~1 week
      }
    )
    (ok true)
  )
)

;; Return game
(define-public (return-game (game-id uint))
  (let (
    (game (unwrap! (map-get? games { game-id: game-id }) err-not-found))
    (borrow-info (unwrap! (map-get? borrowed-games { game-id: game-id }) err-not-borrowed))
  )
    (asserts! (is-eq tx-sender (get borrower borrow-info)) err-unauthorized)

    (map-set games
      { game-id: game-id }
      (merge game { available: true })
    )
    (map-delete borrowed-games { game-id: game-id })
    (ok true)
  )
)

;; Report missing pieces
(define-public (report-missing-pieces (game-id uint) (description (string-ascii 200)))
  (let ((current-height stacks-block-height))
    (asserts! (is-some (map-get? games { game-id: game-id })) err-not-found)
    (map-set missing-pieces
      { game-id: game-id, reporter: tx-sender }
      {
        description: description,
        reported-at: current-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Resolve missing pieces report (owner only)
(define-public (resolve-missing-pieces (game-id uint) (reporter principal))
  (let ((report (unwrap! (map-get? missing-pieces { game-id: game-id, reporter: reporter }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set missing-pieces
      { game-id: game-id, reporter: reporter }
      (merge report { resolved: true })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-game (game-id uint))
  (map-get? games { game-id: game-id })
)

(define-read-only (get-borrow-info (game-id uint))
  (map-get? borrowed-games { game-id: game-id })
)

(define-read-only (get-available-games-for-players (player-count uint))
  (ok player-count) ;; Placeholder - would need contract iteration in full implementation
)

(define-read-only (is-overdue (game-id uint))
  (match (map-get? borrowed-games { game-id: game-id })
    borrow-info (ok (> stacks-block-height (get due-date borrow-info)))
    (ok false)
  )
)
