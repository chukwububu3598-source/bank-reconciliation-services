;; Bank Reconciliation Engine
;; Smart contract for automated transaction matching and discrepancy management

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_TRANSACTION_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_ALREADY_MATCHED (err u103))
(define-constant ERR_DISCREPANCY_NOT_FOUND (err u104))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var transaction-id-counter uint u0)
(define-data-var discrepancy-id-counter uint u0)
(define-data-var reconciliation-id-counter uint u0)

;; Transaction status constants
(define-constant STATUS_PENDING u1)
(define-constant STATUS_MATCHED u2)
(define-constant STATUS_EXCEPTION u3)
(define-constant STATUS_RESOLVED u4)

;; Transaction type constants
(define-constant TYPE_BANK_STATEMENT u1)
(define-constant TYPE_BOOK_ENTRY u2)

;; Data maps
(define-map transactions
  uint
  {
    transaction-type: uint,
    reference-number: (string-ascii 30),
    amount: uint,
    transaction-date: uint,
    description: (string-ascii 100),
    account-number: (string-ascii 20),
    status: uint,
    matched-with: (optional uint),
    created-by: principal,
    created-at: uint
  }
)

(define-map discrepancies
  uint
  {
    transaction-id: uint,
    discrepancy-type: (string-ascii 20),
    amount-difference: int,
    description: (string-ascii 150),
    priority-level: uint,
    status: uint,
    assigned-to: (optional principal),
    resolution-notes: (optional (string-ascii 200)),
    created-at: uint
  }
)

(define-map reconciliation-sessions
  uint
  {
    session-name: (string-ascii 30),
    account-number: (string-ascii 20),
    reconciliation-date: uint,
    opening-balance: uint,
    closing-balance: uint,
    total-matched: uint,
    total-exceptions: uint,
    status: uint,
    reconciled-by: principal,
    created-at: uint
  }
)

(define-map audit-trail
  { transaction-id: uint, action-type: (string-ascii 15) }
  {
    action-description: (string-ascii 100),
    performed-by: principal,
    timestamp: uint,
    previous-status: uint,
    new-status: uint
  }
)

;; Authorization check
(define-private (is-authorized (caller principal))
  (or (is-eq caller (var-get contract-owner))
      (is-some (map-get? transactions u1))))

;; Add transaction
(define-public (add-transaction (transaction-type uint) (reference-number (string-ascii 30)) (amount uint) (transaction-date uint) (description (string-ascii 100)) (account-number (string-ascii 20)))
  (let ((transaction-id (+ (var-get transaction-id-counter) u1)))
    (if (> amount u0)
      (begin
        (map-set transactions transaction-id {
          transaction-type: transaction-type,
          reference-number: reference-number,
          amount: amount,
          transaction-date: transaction-date,
          description: description,
          account-number: account-number,
          status: STATUS_PENDING,
          matched-with: none,
          created-by: tx-sender,
          created-at: stacks-block-height
        })
        (map-set audit-trail { transaction-id: transaction-id, action-type: "CREATE" } {
          action-description: "Transaction added to system",
          performed-by: tx-sender,
          timestamp: stacks-block-height,
          previous-status: u0,
          new-status: STATUS_PENDING
        })
        (var-set transaction-id-counter transaction-id)
        (ok transaction-id))
      ERR_INVALID_AMOUNT)))

;; Match transactions
(define-public (match-transactions (bank-transaction-id uint) (book-transaction-id uint))
  (match (map-get? transactions bank-transaction-id)
    bank-tx
    (match (map-get? transactions book-transaction-id)
      book-tx
      (if (and (is-eq (get status bank-tx) STATUS_PENDING)
               (is-eq (get status book-tx) STATUS_PENDING)
               (is-eq (get amount bank-tx) (get amount book-tx))
               (is-authorized tx-sender))
        (begin
          (map-set transactions bank-transaction-id (merge bank-tx {
            status: STATUS_MATCHED,
            matched-with: (some book-transaction-id)
          }))
          (map-set transactions book-transaction-id (merge book-tx {
            status: STATUS_MATCHED,
            matched-with: (some bank-transaction-id)
          }))
          (map-set audit-trail { transaction-id: bank-transaction-id, action-type: "MATCH" } {
            action-description: "Matched with book transaction",
            performed-by: tx-sender,
            timestamp: stacks-block-height,
            previous-status: STATUS_PENDING,
            new-status: STATUS_MATCHED
          })
          (ok true))
        ERR_ALREADY_MATCHED)
      ERR_TRANSACTION_NOT_FOUND)
    ERR_TRANSACTION_NOT_FOUND))

;; Create discrepancy
(define-public (create-discrepancy (transaction-id uint) (discrepancy-type (string-ascii 20)) (amount-difference int) (description (string-ascii 150)) (priority-level uint))
  (match (map-get? transactions transaction-id)
    transaction-data
    (if (is-authorized tx-sender)
      (let ((discrepancy-id (+ (var-get discrepancy-id-counter) u1)))
        (map-set discrepancies discrepancy-id {
          transaction-id: transaction-id,
          discrepancy-type: discrepancy-type,
          amount-difference: amount-difference,
          description: description,
          priority-level: priority-level,
          status: STATUS_PENDING,
          assigned-to: none,
          resolution-notes: none,
          created-at: stacks-block-height
        })
        (map-set transactions transaction-id (merge transaction-data { status: STATUS_EXCEPTION }))
        (var-set discrepancy-id-counter discrepancy-id)
        (ok discrepancy-id))
      ERR_NOT_AUTHORIZED)
    ERR_TRANSACTION_NOT_FOUND))

;; Resolve discrepancy
(define-public (resolve-discrepancy (discrepancy-id uint) (resolution-notes (string-ascii 200)))
  (match (map-get? discrepancies discrepancy-id)
    discrepancy-data
    (if (is-authorized tx-sender)
      (begin
        (map-set discrepancies discrepancy-id (merge discrepancy-data {
          status: STATUS_RESOLVED,
          assigned-to: (some tx-sender),
          resolution-notes: (some resolution-notes)
        }))
        (match (map-get? transactions (get transaction-id discrepancy-data))
          transaction-data
          (map-set transactions (get transaction-id discrepancy-data) (merge transaction-data { status: STATUS_RESOLVED }))
          true)
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_DISCREPANCY_NOT_FOUND))

;; Start reconciliation session
(define-public (start-reconciliation (session-name (string-ascii 30)) (account-number (string-ascii 20)) (opening-balance uint) (closing-balance uint))
  (let ((reconciliation-id (+ (var-get reconciliation-id-counter) u1)))
    (if (is-authorized tx-sender)
      (begin
        (map-set reconciliation-sessions reconciliation-id {
          session-name: session-name,
          account-number: account-number,
          reconciliation-date: stacks-block-height,
          opening-balance: opening-balance,
          closing-balance: closing-balance,
          total-matched: u0,
          total-exceptions: u0,
          status: STATUS_PENDING,
          reconciled-by: tx-sender,
          created-at: stacks-block-height
        })
        (var-set reconciliation-id-counter reconciliation-id)
        (ok reconciliation-id))
      ERR_NOT_AUTHORIZED)))

;; Update reconciliation summary
(define-public (update-reconciliation-summary (reconciliation-id uint) (total-matched uint) (total-exceptions uint))
  (match (map-get? reconciliation-sessions reconciliation-id)
    reconciliation-data
    (if (is-eq tx-sender (get reconciled-by reconciliation-data))
      (begin
        (map-set reconciliation-sessions reconciliation-id (merge reconciliation-data {
          total-matched: total-matched,
          total-exceptions: total-exceptions,
          status: (if (is-eq total-exceptions u0) STATUS_RESOLVED STATUS_EXCEPTION)
        }))
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_TRANSACTION_NOT_FOUND))

;; Get reconciliation statistics
(define-read-only (get-reconciliation-stats (account-number (string-ascii 20)))
  (let ((matched-count u0)  ;; In real implementation, this would calculate from maps
        (exception-count u0)
        (pending-count u0))
    (ok {
      matched: matched-count,
      exceptions: exception-count,
      pending: pending-count
    })))

;; Read-only functions
(define-read-only (get-transaction (transaction-id uint))
  (map-get? transactions transaction-id))

(define-read-only (get-discrepancy (discrepancy-id uint))
  (map-get? discrepancies discrepancy-id))

(define-read-only (get-reconciliation-session (reconciliation-id uint))
  (map-get? reconciliation-sessions reconciliation-id))

(define-read-only (get-audit-record (transaction-id uint) (action-type (string-ascii 15)))
  (map-get? audit-trail { transaction-id: transaction-id, action-type: action-type }))

(define-read-only (get-transaction-count)
  (var-get transaction-id-counter))

(define-read-only (get-discrepancy-count)
  (var-get discrepancy-id-counter))


;; title: reconciliation-engine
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

