#lang racket/base
;; The runs of commands (docs/KERNEL.md §10.1): the number the next one gets, and the last ones that ended. Written on the
;; loop's thread only; one value in one box, so that a loop thread killed by Stop leaves all of a step or none of it.
(require racket/treelist)
(provide (struct-out run) next-run allocate-run! record-run! recent-runs last-run)

;; One finished run of a command. repeatable?: whether Repeat may take it (the palette itself never is).
(struct run (id invocation owner started repeatable?) #:transparent)

(struct state (next runs) #:authentic)
(define log (box (state 1 (treelist))))
;; box-cas! may fail for no reason, on an ARM processor (#924), so it is tried again.
(define (update! f)
  (define old (unbox log))
  (unless (box-cas! log old (f old)) (update! f)))

(define (next-run) (state-next (unbox log)))
(define (allocate-run!)
  (define id (next-run))
  (update! (lambda (s) (state (add1 id) (state-runs s))))
  id)

(define limit 1000)
(define (record-run! r)
  (update! (lambda (s)
             (define runs (treelist-add (state-runs s) r))
             (state (state-next s) (if (> (treelist-length runs) limit) (treelist-rest runs) runs)))))

;; Newest first.
(define (recent-runs n)
  (define runs (state-runs (unbox log)))
  (reverse (treelist->list (treelist-drop runs (max 0 (- (treelist-length runs) n))))))
(define (last-run) (for/first ([r (in-list (recent-runs limit))] #:when (run-repeatable? r)) r))
