#lang rackmac/part
;; What a commit does to a document's past. Pure, and it takes nothing on trust: a commit that says it is an undo is one only if
;; it is the change that undo would make here. So the same commits always give the same past.
(require racket/list rackmac/documents rackmac/text rackmac/undo)
(provide past-from record-commit change-for step-labels)

(define (past-from version) (past version empty-history #f #f))

(define (record-commit p c)
  (define moved (and (memq (purpose-of c) '(undo redo)) (history-after p (purpose-of c) (commit-before c) (commit-change c))))
  (cond
    [moved (past (commit-version c) moved #f #f)]
    [(eq? (purpose-of c) 'background)
     (past (commit-version c) (history-map (past-history p) (commit-change c) (commit-before c)) (past-group p) #f)]
    [else
     (define group (if (joins? (past-last p) c) (past-group p) (commit-version c)))
     (past (commit-version c)
           (history-record (past-history p) (commit-change c) (commit-before c)
                           #:label (hash-ref (commit-note c) 'label #f) #:group group #:time (commit-time c))
           group c)]))
(define (purpose-of c) (hash-ref (commit-note c) 'purpose 'edit))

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

;; One command's changes are one step. So is typing without a pause, where each change touches the one before and none says that it
;; begins a step.
(define longest-pause-ms 500)
(define (joins? last c)
  (and last
       (or (and (commit-run c) (eqv? (commit-run c) (commit-run last)))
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
