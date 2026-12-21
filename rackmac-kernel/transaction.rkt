#lang racket/base
;; Transaction, the pure half: changes, transactions, applying one, undo (docs/KERNEL.md §4.1 to §4.3, §4.7). Committing
;; to the running editor is store.rkt's.
(require racket/contract/base
         "private/ambient.rkt" "private/change.rkt" "private/history.rkt" "private/transaction.rkt" "private/value.rkt")

(define count/c exact-nonnegative-integer?)
(define source/c (or/c #f (and/c path? complete-path?)))

(provide
 gen:change
 (contract-out
  [change? (-> any/c boolean?)]
  [change-apply (-> change? any/c (values any/c change?))]
  [change-rebase (-> change? change? (or/c #f change?))]
  [change-merge (-> change? change? (or/c #f change?))]
  [change-neutral? (-> change? boolean?)]
  [change-map-selection (-> change? any/c any/c)]
  [change-sequence (-> (listof change?) change?)]
  [open-change (-> symbol? any/c source/c change?)]
  [close-change (-> docref? change?)]
  [view-change (-> view-id? (or/c #f view-state?) change?)]
  [focus-change (-> (or/c #f view-id?) change?)]
  [layout-change (-> any/c change?)]
  [message-change (-> message? change?)]
  [saved-change (-> docref? (or/c #f count/c) change?)]
  [source-change (-> docref? source/c change?)]
  [mode-change (-> (or/c docref? view-id?) symbol? boolean? change?)]
  [struct transaction
    ([root root?] [change change?] [base count/c] [label (or/c #f string?)] [undoable? boolean?] [origin origin?])
    #:omit-constructor]
  [struct origin ([owner owner?] [event (or/c #f 'person)] [command (or/c #f symbol?)] [run (or/c #f count/c)]) #:omit-constructor]
  [make-transaction (->* (root? change? #:base count/c) (#:label (or/c #f string?) #:undoable? boolean?) transaction?)]
  [root-version (-> workspace? root? (or/c #f count/c))]
  [apply-transaction (-> workspace? transaction? (values workspace? transaction?))]
  [history? (-> any/c boolean?)]
  [undo-transaction (-> workspace? root? (or/c #f transaction?))]
  [redo-transaction (-> workspace? root? (or/c #f transaction?))]
  [history-labels (-> workspace? root? (values (listof string?) (listof string?)))]))
