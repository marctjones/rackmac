#lang racket/base
;; Undo for any kind of value (docs/KERNEL.md §4.7): an immutable tree of steps. Each step holds the change from its
;; parent's value to its own and the inverse; Redo follows the branch last left. A history holds changes only, so it
;; works for every kind that implements gen:change.
;;
;; The two changes beside the current step always fit the value as it is now: undoing or redoing a step stores the
;; inverse that applying it really gave, and a change that is not a step (derived data) moves every stored change past
;; itself, once, when it is committed (history-transform).
(require "change.rkt")
(provide history? empty-history history-record history-undo history-redo history-move history-transform
         history-undo-labels history-redo-labels history-current)

;; parent: #f at the root, and at a step beyond which nothing can be undone any more.
;; group: what a later run must equal to be joined to this step as typing, or #f.
(struct step (parent forward inverse label run time group children last-child) #:transparent)
(struct history (steps current next)
  #:authentic
  #:property prop:custom-write
  (lambda (h port mode) (fprintf port "#<history: ~a steps>" (sub1 (hash-count (history-steps h))))))

(define empty-history (history (hasheqv 0 (step #f #f #f #f #f 0 #f '() #f)) 0 1))

(define (ref h id) (hash-ref (history-steps h) id))
(define (put h id s) (history (hash-set (history-steps h) id s) (history-current h) (history-next h)))
(define (at h id) (history (history-steps h) id (history-next h)))

;; A change was made at the current step. It joins that step when both belong to one run, or when both are typing
;; (`group`), the runs follow each other (`previous-run`), the pause was short, and the kind can merge them.
(define (history-record h forward inverse #:label [label #f] #:run [run #f] #:time [time 0] #:group [group #f]
                        #:previous-run [previous-run #f] #:group-ms [group-ms 500])
  (define id (history-current h))
  (define s (ref h id))
  (define open? (and (step-parent s) (null? (step-children s))))
  (define (join f i #:run [run (step-run s)])
    (put h id (struct-copy step s [forward f] [inverse i] [label (or (step-label s) label)] [run run] [time time])))
  (define typed? (and open? group (equal? group (step-group s)) run (equal? (step-run s) previous-run)
                      (<= 0 (- time (step-time s)) group-ms)))
  (define merged (and typed? (change-merge (step-forward s) forward)))
  (define merged-inverse (and merged (change-merge inverse (step-inverse s))))
  (cond
    [(and open? run (equal? run (step-run s)))
     (join (change-sequence (list (step-forward s) forward)) (change-sequence (list inverse (step-inverse s))))]
    [merged-inverse (join merged merged-inverse #:run run)]
    [else
     (define new (history-next h))
     (define parent (struct-copy step s [children (cons new (step-children s))] [last-child new]))
     (define added (step id forward inverse label run time group '() #f))
     (history (hash-set* (history-steps h) id parent new added) new (add1 new))]))

;; What Undo applies: (values change label step-to-go-to), or three #f.
(define (history-undo h)
  (define s (ref h (history-current h)))
  (if (step-parent s) (values (step-inverse s) (step-label s) (step-parent s)) (values #f #f #f)))
(define (history-redo h)
  (define id (step-last-child (ref h (history-current h))))
  (define s (and id (ref h id)))
  (if s (values (step-forward s) (step-label s) id) (values #f #f #f)))

;; The history after applying such a change; `inverse` is what applying it gave.
(define (history-move h to inverse)
  (define from (history-current h))
  (define s (ref h from))
  (cond
    [(eqv? (step-parent s) to)
     (define parent (struct-copy step (ref h to) [last-child from]))
     (at (put (put h from (struct-copy step s [forward inverse])) to parent) to)]
    [(memv to (step-children s))
     (at (put (put h to (struct-copy step (ref h to) [inverse inverse])) from (struct-copy step s [last-child to])) to)]
    [else (raise-arguments-error 'history-move "not a neighbour of the current step" "current" from "to" to)]))

;; Every stored change moved past `c`, a change of the current value that is not a step. Where a kind cannot rebase, the
;; steps beyond are cut off: Undo stops there rather than doing something wrong.
(define (history-transform h c)
  (if (change-neutral? c) h (transform-up h (history-current h) c #f)))

(define (transform-up h id c came-from)
  (define h1 (for/fold ([h h]) ([child (in-list (step-children (ref h id)))] #:unless (eqv? child came-from))
               (transform-down h child c)))
  (define s (ref h1 id))
  (cond
    [(not (step-parent s)) h1]
    [else
     (define inverse (change-rebase (step-inverse s) c))
     (define above (and inverse (change-rebase c (step-inverse s))))
     (if above
         (transform-up (put h1 id (struct-copy step s [inverse inverse])) (step-parent s) above id)
         (put h1 id (struct-copy step s [parent #f] [forward #f] [inverse #f])))]))

(define (transform-down h id c)
  (define s (ref h id))
  (define forward (change-rebase (step-forward s) c))
  (define below (and forward (change-rebase c (step-forward s))))
  (cond
    [below (for/fold ([h (put h id (struct-copy step s [forward forward]))]) ([child (in-list (step-children s))])
             (transform-down h child below))]
    [else
     (define parent (ref h (step-parent s)))
     (define kept (remv id (step-children parent)))
     (put h (step-parent s) (struct-copy step parent [children kept] [last-child (and (pair? kept) (car kept))]))]))

;; Newest first. Redo's are the ones pressing it again and again would redo.
(define (history-undo-labels h)
  (let loop ([id (history-current h)])
    (define s (ref h id))
    (if (step-parent s) (cons (or (step-label s) "Change") (loop (step-parent s))) '())))
(define (history-redo-labels h)
  (let loop ([id (step-last-child (ref h (history-current h)))])
    (if id (let ([s (ref h id)]) (cons (or (step-label s) "Change") (loop (step-last-child s)))) '())))
