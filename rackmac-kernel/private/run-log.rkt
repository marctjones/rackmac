#lang racket/base
;; The runs of commands (docs/KERNEL.md §10.1): the number the next one gets, and the last ones that ended. Written on the
;; loop's thread only; one value in one box, so that a loop thread killed by Stop leaves all of a step or none of it.
(require racket/treelist "context.rkt" "presented.rkt" "resolve.rkt" "value.rkt")
(provide (struct-out run) next-run allocate-run! record-run! recent-runs last-run)

;; One finished run of a command. repeatable?: whether Repeat may take it (the palette itself never is).
(struct run (id invocation owner started repeatable?) #:transparent)

;; last: the last one that Repeat may take, as it was, since Repeat asks its subject again. The others are kept without the documents' content.
(struct state (next runs last) #:authentic)
(define log (box (state 1 (treelist) #f)))
;; box-cas! may fail for no reason, on an ARM processor (#924), so it is tried again.
(define (update! f)
  (define old (unbox log))
  (unless (box-cas! log old (f old)) (update! f)))

(define (next-run) (state-next (unbox log)))
(define (allocate-run!)
  (define id (next-run))
  (update! (lambda (s) (state (add1 id) (state-runs s) (state-last s))))
  id)

(define limit 1000)
(define (record-run! r)
  (define slim (without-content r))
  (update! (lambda (s)
             (define runs (treelist-add (state-runs s) slim))
             (state (state-next s) (if (> (treelist-length runs) limit) (treelist-rest runs) runs) (if (run-repeatable? r) r (state-last s))))))

;; A context has the workspace, and so all that was open then, as it was then: a thousand of them would keep every version and every closed document in memory.
;; What a run is written down with (step.rkt) needs which documents there were, and not what was in them.
(define (without-content r)
  (define inv (run-invocation r))
  (define ctx (invocation-context inv))
  (define chain (context-scope ctx))
  (define w (without-values (context-workspace ctx)))
  (define scope (scope-chain (scope-chain-levels chain) (scope-chain-kinds chain) w (scope-chain-registry chain)))
  (struct-copy run r [invocation (struct-copy invocation inv [context (struct-copy context ctx [workspace w] [scope scope] [subject no-subject])])]))
(define (without-values w)
  (struct-copy workspace w
               [documents (for/hasheqv ([(ref d) (in-hash (workspace-documents w))]) (values ref (new-document-record ref (document-record-kind d) #f (document-record-source d) #:version (document-record-version d))))]))

;; Newest first.
(define (recent-runs n)
  (define runs (state-runs (unbox log)))
  (reverse (treelist->list (treelist-drop runs (max 0 (- (treelist-length runs) n))))))
(define (last-run) (state-last (unbox log)))
