#lang racket/base
;; Committing: the only way the running editor's state changes (docs/KERNEL.md §4.4 to §4.6), and Stop's rollback (§10.3).
(require racket/contract/base racket/match racket/treelist
         "ambient.rkt" "change.rkt" "errors.rkt" "invoker.rkt" "kinds.rkt" "kstate.rkt" "registry.rkt" "resolve.rkt"
         "service.rkt" "transaction.rkt" "value.rkt")
(provide commit! commit-on-loop! call-on-loop-thread on-loop? recent-commits recent-runs last-run allocate-run! record-run! roll-back-run!)

;; Which thread is the loop's: a cell no other thread inherits.
(define loop-cell (make-thread-cell #f))
(define (on-loop?) (thread-cell-ref loop-cell))
(define (call-on-loop-thread thunk) (thread-cell-set! loop-cell #t) (thunk))

(define (as-list v) (if (list? v) v (list v)))

;; From a command's body, a hook or a listener. A confined body's thread hands the commit to the loop, which waits for it.
(define (commit! txs)
  (cond
    [(on-loop?) (commit-on-loop! (as-list txs) (current-run))]
    [(current-door) => (lambda (door)
                         (define run (current-run))
                         (door-call door (lambda () (if (on-loop?) (commit-on-loop! (as-list txs) run) (raise-off-loop)))))]
    [else (raise-off-loop)]))
(define (raise-off-loop)
  (raise-refused "commit!: only a running command commits directly; a task or another thread uses task-commit!"))

(define depth-limit 20)
(define commit-depth (make-parameter 0))   ; commits inside listeners
(define filtering? (make-parameter #f))

;; run: the active-run the transactions are made in, or #f.
(define (commit-on-loop! txs run)
  (when (filtering?) (raise-refused "commit!: a filter may not commit"))
  (when (>= (commit-depth) depth-limit) (raise-refused "commit!: listeners kept committing in answer to each other"))
  (define s (current-kstate))
  (define r (current-registry))
  (define result
    (with-handlers ([exn:fail:kernel:stale? (lambda (e) 'stale)])
      (for/fold ([p (pending (kstate-workspace s) (kstate-commits s) '())]) ([tx (in-list txs)])
        #:break (symbol? p)
        (commit-one p tx run r))))
  (match result
    [(? symbol? why) why]
    [(pending w commits new)
     (kstate-replace! s #:workspace w #:commits (trim commits run))
     (tell-listeners (reverse new) r)
     'committed]))

;; The workspace so far, the log so far, and this call's commits, newest first.
(struct pending (workspace commits new) #:authentic)

(define (commit-one p tx run r)
  (match-define (pending w commits new) p)
  (define root (transaction-root tx))
  (define version (root-version w root))
  (define moved (and version (bring-up-to-date tx version commits)))
  (cond
    [(not version) 'gone]
    [(not moved) 'stale]
    [else
     (check-authority moved run)
     (define filtered (apply-filters moved w r))
     (define-values (applied inverse) (apply-transaction w filtered))
     (check-value applied filtered r)
     (define time (now-ms))
     (define run-id (origin-run (transaction-origin filtered)))
     (define after (record-in-history applied filtered inverse #:time time #:previous-run (and run-id (sub1 run-id))
                                      #:group-ms (kernel-setting 'kernel.typing-group-ms 500)))
     (define c (commit (next-seq commits) filtered inverse w after time))
     (pending after (treelist-add commits c) (cons c new))]))

(define (next-seq commits) (if (treelist-empty? commits) 1 (add1 (commit-seq (treelist-last commits)))))

;; tx for the root as it is now, or #f. The workspace's own changes name documents and views by id and always still mean
;; the same; a document's is rebased over what was committed on it since, which the log must still hold.
(define (bring-up-to-date tx version commits)
  (define behind (- version (transaction-base tx)))
  (cond
    [(zero? behind) tx]
    [(negative? behind) #f]
    [(eq? (transaction-root tx) 'workspace) (with-base tx version)]
    [else
     (define missed (last-changes-of (transaction-root tx) behind commits))
     (define rebased (and missed (for/fold ([c (transaction-change tx)]) ([over (in-list missed)]) #:break (not c) (change-rebase c over))))
     (and rebased (with-base (with-change tx rebased) version))]))

;; The last n changes of the root, oldest first, or #f when the log no longer holds them.
(define (last-changes-of root n commits)
  (let loop ([i (sub1 (treelist-length commits))] [n n] [found '()])
    (cond [(zero? n) found]
          [(negative? i) #f]
          [else
           (define tx (commit-transaction (treelist-ref commits i)))
           (if (equal? (transaction-root tx) root)
               (loop (sub1 i) (sub1 n) (cons (transaction-change tx) found))
               (loop (sub1 i) n found))])))

;; A confined owner changes the document its command was run on, and may show a message. Anything else needs a capability,
;; which the broker's own commands check (docs/TRUST.md §9).
(define (check-authority tx run)
  (define o (origin-owner (transaction-origin tx)))
  (when (eq? (owner-layer o) 'confined)
    (define root (transaction-root tx))
    (define change (transaction-change tx))
    (unless (or (and (message-change? change) (eq? (message-owner (message-change-message change)) o))
                (and run (docref? root) (equal? root (active-run-document run))))
      (raise-refused "~a is confined and may change only the document its command was run on" (owner-id o)))))

;; Innermost scope first. A filter that fails was reported, and is passed over.
(define (apply-filters tx w r)
  (cond
    [(null? (entries-of r 'commit-filter)) tx]
    [else
     (for/fold ([tx tx]) ([e (in-list (resolve-every 'commit-filter (root-scope-chain w r (transaction-root tx))))])
       (define o (entry-owner e))
       (define answer (with-handlers ([exn:fail? (lambda (x) (report-once o (entry-key e) x) tx)])
                        (parameterize ([filtering? #t]) ((entry-value e) tx w))))
       (cond
         [(not answer) (raise-refused "~a refused the change (~a)" (entry-key e) (owner-id o))]
         [(eq? answer tx) tx]
         [(eq? (owner-layer o) 'confined)
          (report! (report 'refused o (entry-key e) "a confined filter may refuse a change, not rewrite it" #f))
          tx]
         ;; Only what is changed may be rewritten: not where, against what, or in whose name.
         [else (with-change tx (transaction-change answer))]))]))

;; A failure of an owner's own code was reported by the invoker; a broken contract around it was not.
(define (report-once o subject x)
  (unless (exn:fail:kernel:owner? x) (report! (report 'error o subject (exn-message x) x))))

;; What a change gives must still be a value of the document's kind.
(define (check-value w tx r)
  (define root (transaction-root tx))
  (define (check kind v)
    (define e (newest-entry r 'document-kind kind))
    (unless e (raise-unknown "commit!: there is no document kind named ~a" kind))
    (unless ((flat-contract-predicate (document-kind-value/c (entry-value e))) v)
      (raise-arguments-error 'commit! "the change does not give a value of the document's kind" "kind" kind "value" v)))
  (cond
    [(docref? root)
     (define d (workspace-document w root))
     (check (document-record-kind d) (document-record-value d))]
    [(open-change? (transaction-change tx))
     (define d (workspace-document w (treelist-last (workspace-order w))))
     (check (document-record-kind d) (document-record-value d))]
    [else (void)]))

;; The log keeps the setting's number of commits, and every one of the run in progress, which Stop may have to undo.
(define (trim commits run)
  (define over (- (treelist-length commits) (kernel-setting 'kernel.commit-log-size 10000)))
  (define (running? c) (and run (eqv? (origin-run (transaction-origin (commit-transaction c))) (active-run-id run))))
  (let loop ([n (max over 0)])
    (cond [(zero? n) commits]
          [(running? (treelist-ref commits (sub1 n))) (loop (sub1 n))]
          [else (treelist-drop commits n)])))

;; In the order they were registered. A listener's failure stops neither the others nor the command.
(define (tell-listeners commits r)
  (define listeners (reverse (entries-of r 'commit-listener)))
  (for ([c (in-list commits)])
    (define tx (commit-transaction c))
    (unless (null? listeners)
      (define chain (root-scope-chain (commit-after c) r (transaction-root tx)))
      (define here (resolve-every 'commit-listener chain))
      (for ([e (in-list listeners)] #:when (memq e here))
        (with-handlers ([exn:fail? (lambda (x) (report-once (entry-owner e) (entry-key e) x))])
          (parameterize ([commit-depth (add1 (commit-depth))]) ((entry-value e) c)))))
    (when (equal? (transaction-root tx) settings-docref) (report-settings c r))))

;; A line of the person's settings that nothing accepts is said once, when it arrives.
(define (report-settings c r)
  (define (problems w) (setting-problems (workspace-ref w settings-docref) r))
  (define before (problems (commit-before c)))
  (for ([p (in-list (problems (commit-after c)))] #:unless (member p before))
    (report! (report 'error person-owner 'settings p #f))))

;; ---- the log (§4.6, §10.1) ------------------------------------------------------------------------

;; Newest first.
(define (newest-of tl n)
  (define len (treelist-length tl))
  (reverse (treelist->list (treelist-drop tl (max 0 (- len n))))))
(define (recent-commits n) (newest-of (kstate-commits (current-kstate)) n))
(define (recent-runs n) (newest-of (kstate-runs (current-kstate)) n))
(define (last-run) (for/first ([r (in-list (recent-runs run-log-size))] #:when (run-repeatable? r)) r))
(define run-log-size 1000)

(define (allocate-run!)
  (define s (current-kstate))
  (kstate-replace! s #:next-run (add1 (kstate-next-run s)))
  (kstate-next-run s))
(define (record-run! r)
  (define s (current-kstate))
  (define runs (treelist-add (kstate-runs s) r))
  (kstate-replace! s #:runs (if (> (treelist-length runs) run-log-size) (treelist-rest runs) runs)))

;; ---- Stop's rollback (§10.3) ----------------------------------------------------------------------

;; The commits of a run that did not end, undone newest first and as commits of their own, since listeners and views have
;; seen them. Nothing else can have committed since: the run held the loop. The second time there is nothing to do.
(define (roll-back-run! id)
  (define s (current-kstate))
  (define all (kstate-commits s))
  (define undone
    (for/list ([i (in-range (sub1 (treelist-length all)) -1 -1)]
               #:break (not (eqv? (origin-run (transaction-origin (commit-transaction (treelist-ref all i)))) id)))
      (treelist-ref all i)))
  (unless (null? undone)
    (define before (commit-before (car (reverse undone))))
    (define-values (w commits new)
      (for/fold ([w (kstate-workspace s)] [commits all] [new '()]) ([c (in-list undone)])
        (define back (commit-inverse c))
        (define root (transaction-root back))
        (define tx (make-transaction root (transaction-change back) #:base (root-version w root) #:label "Stop" #:undoable? #f))
        (define-values (after inverse) (apply-transaction w tx))
        (define restored (restore-histories after before))
        (define back-commit (commit (next-seq commits) tx inverse w restored (now-ms)))
        (values restored (treelist-add commits back-commit) (cons back-commit new))))
    (kstate-replace! s #:workspace w #:commits commits)
    (tell-listeners (reverse new) (current-registry))))
