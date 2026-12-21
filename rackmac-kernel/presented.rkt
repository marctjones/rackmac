#lang racket/base
;; What is on screen and where it lives (docs/PRESENTATIONS.md §5, §8.1).
(require racket/contract/base "private/presentable.rkt" "private/presented.rkt" "private/value.rkt")

(define count/c exact-nonnegative-integer?)

(provide
 (contract-out
  [struct presented ([value presentable?] [address address?] [version count/c] [type (or/c #f symbol?)])]
  [struct address ([root root?] [path list?])]
  [struct subject ([focus (or/c #f presented?)] [selection (listof presented?)] [range (or/c #f text-range?)])]
  [no-subject subject?]
  [struct text-range ([ref docref?] [from count/c] [to count/c])]
  [present-root (->* (workspace? docref?) (#:type (or/c #f symbol?)) (or/c #f presented?))]
  [resolve-address (-> workspace? address? any/c)]
  [refresh-presented (-> workspace? presented? (or/c #f presented?))]))
