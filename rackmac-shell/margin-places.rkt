#lang racket/base
;; What of a view's document is edited in the margin of a page now, such as its header, or at the foot of one, as a footnote (margins.rkt). rackmac/shell offers margin-of to parts:
;; the document's commands act there then, and not at the selection of the text.
(require racket/contract/base (only-in "../rackmac-kernel/command.rkt" context? context-view))
(provide
 (contract-out
  ;; place: (cons 'edge name) for a header or footer, by the page-edge-name of it, and (cons 'foot name) for what `page-feet` has under that name. from, to: what is selected in it.
  [margin-of (-> context? (or/c #f (list/c pair? exact-nonnegative-integer? exact-nonnegative-integer?)))]
  [margin-in (-> any/c (or/c #f list?))]             ; the same of a view
  [set-margin! (-> any/c (or/c #f (list/c pair? exact-nonnegative-integer? exact-nonnegative-integer?)) void?)]))

(define open (make-hasheqv))      ; view -> (list place from to)
(define (margin-in view) (hash-ref open view #f))
(define (margin-of ctx) (margin-in (context-view ctx)))
(define (set-margin! view its) (if its (hash-set! open view its) (hash-remove! open view)))
