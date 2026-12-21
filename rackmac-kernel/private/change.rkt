#lang racket/base
;; gen:change: a described edit of one value (docs/KERNEL.md §4.1), and the change that is several in a row.
(require racket/generic)
(provide gen:change change? change-apply change-merge change-neutral? change-map-selection
         (rename-out [rebase change-rebase])
         change-sequence change-sequence? change-sequence-changes)

(define-generics change
  (change-apply change value)              ; -> (values new-value inverse-change)
  (change-rebase change over)              ; -> (or/c #f change?)
  (change-merge change later)              ; -> (or/c #f change?)
  (change-neutral? change)                 ; -> boolean?: no other change needs rebasing over this one
  (change-map-selection change selection)  ; -> a selection of the new value
  #:fallbacks
  [(define (change-rebase c over) #f)
   (define (change-merge c later) #f)
   (define (change-neutral? c) #f)
   (define (change-map-selection c selection) selection)])

;; `over` may be a sequence, which no kind's own method has to know: c moves past each part in turn.
(define (rebase c over)
  (cond
    [(change-neutral? over) c]
    [(sequence? over)
     (for/fold ([c c]) ([o (in-list (sequence-changes over))]) #:break (not c) (rebase c o))]
    [else (change-rebase c over)]))

;; Several changes of one value, first to last. Built with change-sequence, which flattens.
(struct sequence (changes)
  #:transparent
  #:methods gen:change
  [(define/generic apply-one change-apply)
   (define/generic neutral-one? change-neutral?)
   (define/generic map-one change-map-selection)
   (define (change-apply s value)
     (define-values (new inverses)
       (for/fold ([v value] [inverses '()]) ([c (in-list (sequence-changes s))])
         (define-values (v* inverse) (apply-one c v))
         (values v* (cons inverse inverses))))
     (values new (change-sequence inverses)))
   (define (change-rebase s over)
     (define-values (rebased _over)
       (for/fold ([acc '()] [over over]) ([c (in-list (sequence-changes s))])
         #:break (not acc)
         (define c* (and over (rebase c over)))
         (if c* (values (cons c* acc) (rebase over c)) (values #f #f))))
     (and rebased (change-sequence (reverse rebased))))
   (define (change-neutral? s) (andmap neutral-one? (sequence-changes s)))
   (define (change-map-selection s selection)
     (for/fold ([sel selection]) ([c (in-list (sequence-changes s))]) (map-one c sel)))])

(define (change-sequence? v) (sequence? v))
(define (change-sequence-changes s) (sequence-changes s))
(define (change-sequence changes)
  (define flat (apply append (for/list ([c (in-list changes)]) (if (sequence? c) (sequence-changes c) (list c)))))
  (if (and (pair? flat) (null? (cdr flat))) (car flat) (sequence flat)))
