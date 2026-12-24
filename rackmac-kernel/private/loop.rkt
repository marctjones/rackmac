#lang racket/base
;; The command loop and Stop (docs/KERNEL.md §7.3, §10.1, §10.3). Two threads of the kernel's. The supervisor holds the
;; queue, as the arguments of its loop; it never runs anyone's code, so it always answers. The loop thread runs one job
;; at a time and holds nothing the next one needs, so Stop may kill it and start another.
(require racket/async-channel racket/match racket/treelist
         "ambient.rkt" "command.rkt" "context.rkt" "errors.rkt" "hook.rkt" "invoker.rkt" "kstate.rkt" "provide.rkt" "resolve.rkt" "service.rkt"
         "store.rkt" "transaction.rkt" "value.rkt" "registry.rkt")
(provide invoke run-command task-commit! stop! start-kernel! kernel-started-evt)

(define-hook before-command [invocation invocation?] #:doc "A command is about to run, with its arguments filled.")
(define-hook after-command [run run?] #:doc "A command ran, and what it changed is committed.")
(define-hook kernel-started #:doc "Rackmac's and the person's extensions are loaded, and no document is open yet.")

;; work: (job -> any), run on the loop thread with breaks off. answer: (outcome -> any), which does not wait, or #f.
;; stopped: posted when the job is stopped or fails; the tasks of its run watch it.
(struct job (name work answer stopped) #:authentic)
(define (make-job name work answer) (job name work answer (make-semaphore)))
(define (stopped-evt j) (semaphore-peek-evt (job-stopped j)))
(define (stopped? j) (posted? (job-stopped j)))
(define (answer! j outcome) (when (job-answer j) ((job-answer j) outcome)))

;; ---- the supervisor -------------------------------------------------------------------------------

(define patience-ms 250)   ; how long a stopped job has to end by itself
(define started (make-semaphore))
(define kernel-started-evt (semaphore-peek-evt started))

;; first-run: the number the current job's run has, if it got as far as having one.
(define (supervise)
  (let loop ([worker (start-worker)] [current #f] [first-run #f] [queue (treelist)] [kill-at #f])
    (cond
      [(and (not current) (not (treelist-empty? queue)))
       (define j (treelist-first queue))
       (define next-run (kstate-next-run (current-kstate)))
       (thread-send worker j)
       (loop worker j next-run (treelist-rest queue) #f)]
      [else
       (define (replace-worker)
         (kill-thread worker)
         (define fresh (start-worker))
         (define cleanup (job (job-name current) (lambda (_) (clean-up current first-run)) (job-answer current) (job-stopped current)))
         (thread-send fresh cleanup)
         (loop fresh cleanup first-run queue #f))
       (sync
        (handle-evt (thread-receive-evt)
                    (lambda (_)
                      (match (thread-receive)
                        [(list 'job j) (loop worker current first-run (treelist-add queue j) kill-at)]
                        ;; Follow-ups go before anything else that is waiting.
                        [(list 'next js) (loop worker current first-run (treelist-append (list->treelist js) queue) kill-at)]
                        [(list 'done (== worker eq?)) (loop worker #f #f queue #f)]
                        [(list 'done _) (loop worker current first-run queue kill-at)]
                        ['stop
                         (cond
                           [(and current (not kill-at))
                            (semaphore-post (job-stopped current))
                            (break-thread worker)
                            (loop worker current first-run queue (+ (current-inexact-monotonic-milliseconds) patience-ms))]
                           [else (loop worker current first-run queue kill-at)])]
                        [(list 'start j)
                         (cond [(posted? started) (answer! j 'started) (loop worker current first-run queue kill-at)]
                               [else (semaphore-post started) (loop worker current first-run (treelist-add queue j) kill-at)])])))
        (if current (handle-evt (thread-dead-evt worker) (lambda (_) (replace-worker))) never-evt)
        (if kill-at (handle-evt (alarm-evt kill-at #t) (lambda (_) (replace-worker))) never-evt))])))
(define (posted? s) (and (sync/timeout 0 (semaphore-peek-evt s)) #t))

(define (start-worker)
  (define boss (current-thread))
  (parameterize-break #f
    (thread
     (lambda ()
       (call-on-loop-thread
        (lambda ()
          (let next ()
            (define j (thread-receive))
            (flush-break)
            ((job-work j) j)
            (thread-send boss (list 'done (current-thread)))
            (next))))))))
;; A Stop that came as the job before this one was ending must not stop this one. The supervisor sends no job before it
;; has heard that the last is done, so any break for that one has arrived by now.
(define (flush-break) (with-handlers ([exn:break? void]) (parameterize-break #t (sleep 0))))

(define supervisor (call-in-kernel (lambda () (thread supervise))))
(define (post! message) (thread-send supervisor message))

;; ---- running an invocation (§10.1) ----------------------------------------------------------------

;; What perform gives when the body ran and its changes are in.
(struct ended (run follow-ups) #:authentic)

(define (invocation-job inv answers answer)
  (make-job (invocation-command inv)
            (lambda (j)
              (define first-run (kstate-next-run (current-kstate)))
              (define outcome
                (with-handlers ([exn:break? (lambda (_) 'stopped)] [(lambda (_) #t) (lambda (e) (cons 'raise e))])
                  (parameterize ([current-answers answers]) (parameterize-break #t (perform j inv answers)))))
              (cond
                [(or (eq? outcome 'stopped) (stopped? j)) (clean-up j first-run)]
                [else
                 (match outcome
                   [(ended r follow-ups)
                    (record-run! r)
                    (cond [(null? follow-ups) (answer! j 'done)] [else (queue-follow-ups j follow-ups answers)])]
                   [(cons 'raise e) (fail j first-run e)]
                   ['asking (void)]
                   [other (answer! j other)])]))
            answer))

;; The command's answer comes when its last follow-up has ended.
(define (queue-follow-ups j invocations answers)
  (define jobs
    (for/list ([inv (in-list invocations)] [left (in-range (length invocations) 0 -1)])
      (define ctx (context-is (invocation-context inv) #:source 'follow-up))
      (invocation-job (struct-copy invocation inv [context ctx]) answers (and (= left 1) (job-answer j)))))
  (post! (list 'next jobs)))

;; A run in the log has ended: a loop thread killed just after that leaves nothing to undo.
(define (in-log? id)
  (define rs (recent-runs 1))
  (and (pair? rs) (>= (run-id (car rs)) id)))
(define (undo-run! first-run)
  (when (> (kstate-next-run (current-kstate)) first-run)
    (roll-back-run! first-run)
    (when (appointed-provider 'documents) (take-back! first-run))))

;; Only the documents service knows what the run changed there. If its provider fails at this too, Rackmac's own takes the
;; cell over and is asked again. Outside the run, which may be the one that was stopped.
(define (take-back! run)
  (define (ask) ((hash-ref (service-ref 'documents (global-scope-chain (current-workspace) (current-registry))) 'take-back) run))
  (define (ask-the-shipped e)
    (unless (newest-entry (current-registry) 'shipped-provider 'documents) (raise e))
    (unload! (appointed-provider 'documents))
    (ask))
  (with-handlers ([exn:fail? (lambda (e) (report! (report 'error (current-owner) 'documents (format "what the command changed could not be put back: ~a" (exn-message e)) e)))])
    (with-handlers ([exn:fail:kernel:owner? ask-the-shipped]) (ask))))

(define (clean-up j first-run)
  (kstate-fence!)
  (fence-cells!)
  (cond
    [(in-log? first-run) (answer! j 'done)]
    [else
     (undo-run! first-run)
     (report! (report 'stopped (current-owner) (job-name j) "stopped, and what it had changed was put back" #f))
     (answer! j 'stopped)]))

;; A command that fails leaves nothing half-done, and its tasks end with it.
(define (fail j first-run e)
  (semaphore-post (job-stopped j))
  (undo-run! first-run)
  (cond
    [(job-answer j) (answer! j (cons 'raise e))]
    [(exn:fail:kernel:owner? e) (void)]   ; the invoker reported it
    [else (report! (report (if (exn:fail:kernel:refused? e) 'refused 'error) (current-owner) (job-name j)
                           (if (exn? e) (exn-message e) (format "~s" e)) e))]))

(define (perform j inv answers)
  (define name (invocation-command inv))
  (define ctx (context-refresh (invocation-context inv)))
  (define (tell message) (report! (report 'info (current-owner) name message #f)))
  (cond
    [(and (context-document ctx) (not (context-record ctx))) (tell "the document was closed") cancelled]
    [else
     (define e (command-of name (context-scope ctx)))
     (define c (entry-value e))
     (check-may-run e (invocation-by inv))
     (cond
       [(not (applies? c ctx)) (tell (format "~a does not apply here" (command-title c))) 'not-applicable]
       [else
        (match-define (filled slots missing) (fill-arguments c (invocation-arguments inv) ctx))
        (cond
          [(null? missing) (run-body j e c inv ctx slots tell)]
          [(have-answers?)
           (define answered (for/fold ([found '()]) ([a (in-list missing)]) #:break (cancelled? found)
                              (define v (next-answer c a))
                              (if (cancelled? v) v (cons v found))))
           (if (cancelled? answered) cancelled (run-body j e c inv ctx (put-answers slots (reverse answered)) tell))]
          [else (ask j c inv ctx slots missing answers) 'asking])])]))

(define (put-answers slots answers)
  (for/fold ([acc '()] [answers answers] #:result (reverse acc)) ([s (in-list slots)])
    (if (eq? s '#:missing) (values (cons (car answers) acc) (cdr answers)) (values (cons s acc) answers))))

;; The loop goes on while the asker asks. The answers come back as the same invocation with its arguments complete.
(define (ask j c inv ctx slots missing answers)
  (define once (make-semaphore 1))
  (define (answered given)
    (when (semaphore-try-wait? once)
      (cond
        [(cancelled? given) (answer! j cancelled)]
        [(not (= (length given) (length missing)))
         (raise-arguments-error 'asker "one answer for each argument asked for is needed" "command" (job-name j) "given" given)]
        [else
         (define complete (struct-copy invocation inv [arguments (put-answers slots given)] [context ctx]))
         (post! (list 'job (invocation-job complete answers (job-answer j))))])))
  ((service-ref 'asker (context-scope ctx)) c missing ctx answered))

(define (run-body j e c inv ctx slots tell)
  (define-values (arguments addresses) (complete-arguments c slots ctx))
  (cond
    [(not arguments) (tell "this item no longer exists") cancelled]
    [else
     (define id (allocate-run!))
     (define time (now-ms))
     (define event (and (memq (context-source ctx) person-sources) 'person))
     (define here (context-is ctx #:run id #:addresses addresses))
     (define complete (struct-copy invocation inv [arguments (drop-trailing slots)] [context here]))
     (define active (active-run id (command-name c) event (context-document ctx) (stopped-evt j)))
     (parameterize ([current-run active])
       (run-hook 'before-command complete)
       (define results (call-command (command-name c) here arguments))
       (define transactions (filter transaction? results))
       (unless (null? transactions)
         (define status (commit-on-loop! transactions active))
         (unless (eq? status 'committed)
           (raise-stale "~a: its change could not be made: ~a" (command-title c)
                        (if (eq? status 'gone) "the document is closed" "the document has moved on"))))
       (define r (run id complete (entry-owner e) time (command-repeatable? c)))
       (run-hook 'after-command r)
       (ended r (filter invocation? results)))]))

;; What was only read from the subject, or left out, at the end of the list need not be said.
(define (drop-trailing slots)
  (let loop ([s (reverse slots)]) (if (and (pair? s) (memq (car s) '(#:subject #:none))) (loop (cdr s)) (reverse s))))

;; ---- asking for a run -----------------------------------------------------------------------------

(define (invoke name ctx #:arguments [arguments '()] #:key [key #f])
  (post! (list 'job (invocation-job (make-invocation name ctx #:arguments arguments #:key key) (current-answers) #f))))

;; Posts what make makes of an answering procedure, and waits for the answer.
(define (post-and-wait who make)
  (when (on-loop?) (raise-refused "~a: the loop cannot wait for itself" who))
  (define reply (make-async-channel))
  (post! (make (lambda (outcome) (async-channel-put reply outcome))))
  (match (async-channel-get reply) [(cons 'raise e) (raise e)] [outcome outcome]))

(define (run-command name ctx #:arguments [arguments '()] #:key [key #f])
  (define inv (make-invocation name ctx #:arguments arguments #:key key))
  (define answers (current-answers))
  (post-and-wait 'run-command (lambda (answer) (list 'job (invocation-job inv answers answer)))))

;; From a task, or any thread that is not the loop's: 'committed, 'stale or 'gone. A refusal is 'stale to a task (§4.4).
(define (task-commit! txs)
  (define run (current-run))
  (define o (current-owner))   ; the loop's thread is the kernel's
  (define (commit)
    (parameterize ([current-run run])
      (with-handlers ([exn:fail:kernel:refused? (lambda (e)
                                                  (report! (report 'refused o #f (exn-message e) e))
                                                  'stale)])
        (commit-on-loop! (if (list? txs) txs (list txs)) run))))
  (if (on-loop?)
      (commit)
      (post-and-wait
       'task-commit!
       (lambda (answer)
         (list 'job
               (make-job 'task-commit!
                         (lambda (j)
                           (answer! j (with-handlers ([exn:break? (lambda (_) (cons 'raise (stopped-error)))]
                                                      [(lambda (_) #t) (lambda (e) (cons 'raise e))])
                                        (parameterize-break #t (commit)))))
                         answer))))))
(define (stopped-error) (exn:fail:kernel:refused "task-commit!: stopped by the person" (current-continuation-marks)))

(define (stop!) (post! 'stop))

;; Says that everything to be loaded is loaded: runs the hook kernel-started, once, and waits for it. Commands run
;; before this too; background work that watches documents starts here.
(define (start-kernel!)
  (define (job-of answer)
    (list 'start
          (make-job 'start-kernel!
                    (lambda (j)
                      (with-handlers ([exn:break? void]) (parameterize-break #t (run-hook 'kernel-started)))
                      (answer! j 'started))
                    answer)))
  (if (on-loop?) (post! (job-of #f)) (post-and-wait 'start-kernel! job-of))
  (void))
