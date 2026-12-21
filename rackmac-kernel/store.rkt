#lang racket/base
;; The store: the running editor's one workspace, and the one stream of commits that changes it (docs/KERNEL.md §4.4 to
;; §4.6).
(require racket/contract/base "private/kstate.rkt" "private/store.rkt" "private/transaction.rkt" "private/value.rkt")

(define count/c exact-nonnegative-integer?)

(provide
 (contract-out
  [current-workspace (-> workspace?)]
  [commit! (-> (or/c transaction? (listof transaction?)) (or/c 'committed 'stale 'gone))]
  [store-evt (-> count/c evt?)]
  [struct commit
    ([seq count/c] [transaction transaction?] [inverse transaction?] [before workspace?] [after workspace?] [time real?])
    #:omit-constructor]
  [recent-commits (-> count/c (listof commit?))]))
