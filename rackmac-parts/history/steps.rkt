#lang rackmac/part
;; What a commit does to a document's past. Pure, and it takes nothing on trust: a commit that says it is an undo is one only if
;; it is the change that undo would make here. So the same commits always give the same past.
(require racket/list rackmac/documents rackmac/text rackmac/undo)
(provide past-from record-commit change-for step-labels)

(define (past-from version) (past version empty-history #f #f #f))

(define (record-commit p c)
  (define whole (before-its-run p c))
  (if whole
      (past (commit-version c) (past-history whole) (past-group whole) (past-last whole) #f)
      (recorded p c (begun p c))))
(define (recorded p c before)
  (define moved (and (memq (purpose-of c) '(undo redo)) (history-after p (purpose-of c) (commit-before c) (commit-change c))))
  (cond
    [moved (past (commit-version c) moved #f #f before)]
    [(eq? (purpose-of c) 'background)
     (past (commit-version c) (history-map (past-history p) (commit-change c) (commit-before c)) (past-group p) #f before)]
    [else
     (define group (if (joins? (past-last p) c) (past-group p) (commit-version c)))
     (past (commit-version c)
           (history-record (past-history p) (commit-change c) (commit-before c)
                           #:label (hash-ref (commit-note c) 'label #f) #:group group #:time (commit-time c))
           group c before)]))
(define (purpose-of c) (hash-ref (commit-note c) 'purpose 'edit))

;; A run that was stopped or failed is changed back, commit by commit. Once the document is what it was before the run's first, its past is that of
;; then again, with what could be redone. It is not when something else changed the document meanwhile; then what the run did are steps with nothing to do.
;; What is kept of the run is a list, (run version value past), and no struct of this part's: a copy of the part that takes its place has to read it.
(define (begun p c)
  (define known (past-before p))
  (define run (commit-run c))
  (if (or (not run) (takes-back c) (and known (eqv? run (first known))))
      known
      (list run (commit-version c) (commit-before c) (past (past-version p) (past-history p) (past-group p) (past-last p) #f))))
(define (before-its-run p c)
  (define known (past-before p))
  (define its (takes-back c))
  (and known its (equal? its (cons (first known) (second known)))
       (same-value? (commit-after c) (third known))
       (fourth known)))
;; The run and the version that a commit takes back, or #f. Only the kernel asks for it, so nobody else's note counts.
(define (takes-back c) (and (eq? (commit-by c) 'kernel) (hash-ref (commit-note c) 'takes-back #f)))

;; The history after this very undo or redo, or #f when it would have been another change.
(define (history-after p purpose value change)
  (define-values (h expected _selection) (step (past-history p) purpose value))
  (and expected (equal? expected change) h))
(define (step h purpose value) ((if (eq? purpose 'undo) history-undo history-redo) h value))

;; The change that undoes or redoes, with the step's label; two #f when there is nothing to do.
(define (change-for p purpose value)
  (define h (past-history p))
  (define-values (_h change _selection) (step h purpose value))
  (define id (and change ((if (eq? purpose 'undo) history-undo-step history-redo-step) h)))
  (values change (and id (history-node-label h id))))

;; One command's changes are one step. So are those that come one after another and say that they are of one group. So is typing without a pause, where each change touches the one before and none says that it
;; begins a step.
(define longest-pause-ms 500)
(define (joins? last c)
  (and last
       (or (and (commit-run c) (eqv? (commit-run c) (commit-run last)))
           (let ([group (hash-ref (commit-note c) 'group #f)]) (and group (equal? group (hash-ref (commit-note last) 'group #f))))
           (and (typing? last) (typing? c) (not (hash-ref (commit-note c) 'new-step? #f))
                (<= 0 (- (commit-time c) (commit-time last)) longest-pause-ms)
                (touch? (commit-inverse last) (commit-change c))))))
(define (typing? c) (hash-ref (commit-note c) 'typing? #f))
;; Two changes of the same document: what the first would take back, and what the second does.
(define (touch? back change)
  (and (document-change? back) (document-change? change)
       (for*/or ([a (in-list (change-places back))] [b (in-list (change-places change))])
         (and (<= (car a) (cdr b)) (<= (car b) (cdr a))))))

;; What Undo would take back, newest first. A group of steps is one. Those before the one that Undo takes have nothing left to
;; do, such as what a command had changed when it was stopped.
(define (step-labels p)
  (define h (past-history p))
  (for/list ([id (in-list (or (memv (history-undo-step h) (history-steps h)) '()))]) (or (history-node-label h id) "Change")))
