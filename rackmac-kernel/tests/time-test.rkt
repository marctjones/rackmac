#lang racket/base
;; The loop, Stop with rollback, limits, tasks and derived values (#885, #886).
(require rackunit racket/file racket/list "../main.rkt" "support.rkt")

(define (add ctx s)
  (define r (context-record ctx))
  (make-transaction (context-document ctx) (text-change (list (list 0 0 s))) #:base (document-record-version r)))

(define-command (loop-politely) #:title "Loop" #:help "Commits, then never ends."
  (commit! (add ctx "half"))
  (let loop () (sleep 0.01) (loop)))
(define-command (loop-stubbornly) #:title "Loop Hard" #:help "Commits, then never ends, and cannot be broken."
  (commit! (add ctx "half"))
  (commit! (make-transaction 'workspace (message-change (make-message "working")) #:base (workspace-version (current-workspace))))
  (parameterize-break #f (let loop () (loop))))
(define-command (swallow) #:title "Swallow" #:help "Catches a break and goes on."
  (commit! (add ctx "half"))
  (with-handlers ([exn:break? void]) (sleep 60))
  (add (context-refresh ctx) "more"))
(define-command (type [s string-type]) #:title "Type" #:help "Types." (add ctx s))

;; Runs the command on another thread, stops it once it has committed, and gives its result.
(define (stopped-result name ref)
  (define ctx (context-on ref))
  (define result (box #f))
  (define t (thread (lambda () (set-box! result (run-command name ctx)))))
  (check-true (eventually (lambda () (regexp-match? #rx"^half" (text-now ref)))))
  (stop!)
  (check-not-false (sync/timeout 5 t))
  (unbox result))

(for ([name '(loop-politely loop-stubbornly swallow)])
  (test-case (format "Stop ends ~a, and the document is as it was" name)
    (define ref (open! "whole"))
    (context-on ref)
    (define before (workspace-document (current-workspace) ref))
    (define messages (workspace-messages (current-workspace)))
    (define runs (map run-id (recent-runs 3)))
    (check-equal? (stopped-result name ref) 'stopped)
    (check-equal? (text-now ref) "whole")
    (define after (workspace-document (current-workspace) ref))
    (check-false (document-modified? after))
    (check-eq? (document-record-history after) (document-record-history before))
    (check-equal? (workspace-messages (current-workspace)) messages)
    (check-equal? (map run-id (recent-runs 3)) runs)
    (check-equal? (report-level (first (recent-reports 1))) 'stopped)
    ;; The loop goes on, and undo with it.
    (check-equal? (run-command 'type (context-on ref) #:arguments '("a ")) 'done)
    (check-equal? (text-now ref) "a whole")
    (commit-as-task! (undo-transaction (current-workspace) ref))
    (check-equal? (text-now ref) "whole")))

(test-case "Stop keeps what was queued, and with nothing running does nothing"
  (define ref (open! ""))
  (define ctx (context-on ref))
  (stop!)
  (define waiting (thread (lambda () (run-command 'loop-politely ctx))))
  (check-true (eventually (lambda () (equal? (text-now ref) "half"))))
  (invoke 'type ctx #:arguments '("kept"))
  (stop!)
  (sync waiting)
  (check-true (eventually (lambda () (equal? (text-now ref) "kept")))))

(test-case "a part's command over its time is ended, and one that keeps failing is turned off"
  (define ref (open! "x"))
  (define-values (o status)
    (with-part 'spinner
      (lambda ()
        (register! 'command 'spin (make-command 'spin (lambda (ctx) (parameterize-break #f (let loop () (loop)))) #:title "Spin" #:help "Spins.")))))
  (check-equal? status 'loaded)
  (for ([_ 3]) (check-exn exn:fail:kernel:owner? (lambda () (run-command 'spin (context-on ref)))))
  (check-true (turned-off? 'spinner))
  (check-false (registry-lookup 'command 'spin)))

(test-case "a part's command that is stopped ends at once"
  (define ref (open! ""))
  (define-values (o _s)
    (with-part 'spinner2 #:limits (limits (* 64 1024 1024) 100 60000 5000)
      (lambda ()
        (register! 'command 'spin2 (make-command 'spin2 (lambda (ctx) (commit! (add ctx "half")) (parameterize-break #f (let loop () (loop)))) #:title "Spin" #:help "Spins.")))))
  (define start (current-inexact-milliseconds))
  (check-equal? (stopped-result 'spin2 ref) 'stopped)
  (check-true (< (- (current-inexact-milliseconds) start) 1000))
  (check-equal? (text-now ref) "")
  (unload o))

(test-case "a part that catches the break of Stop is ended all the same, and it counts as no failure of the part"
  (define ref (open! ""))
  (define-values (o _s)
    (with-part 'catcher #:limits (limits (* 64 1024 1024) 100 60000 5000)
      (lambda ()
        (register! 'command 'catch
                   (make-command 'catch #:title "Catch" #:help "Goes on after a break."
                                 (lambda (ctx)
                                   (commit! (add ctx "half"))
                                   (let loop () (with-handlers ([(lambda (_) #t) void]) (sleep 60)) (loop))))))))
  (check-equal? (stopped-result 'catch ref) 'stopped)
  (check-equal? (text-now ref) "")
  (check-equal? (map report-level (reports-about 'catcher)) '())
  (unload o))

(test-case "a part's slow command is reported by name"
  (define ref (open! ""))
  (define-values (o _s)
    (with-part 'sluggish
      (lambda () (register! 'command 'slow (make-command 'slow (lambda (ctx) (sleep 0.08)) #:title "Slow" #:help "Sleeps.")))))
  (run-command 'slow (context-on ref))
  (check-equal? (map report-level (reports-about 'sluggish)) '(slow))
  (unload o))

(test-case "a task commits against a snapshot: moved past typing, dropped when it cannot be"
  (define ref (open! "hello"))
  (define base (root-version (current-workspace) ref))
  (commit-as-task! (insert ref 0 ">> "))
  (check-equal? (task-commit! (insert ref 5 " world" #:base base)) 'committed)
  (check-equal? (text-now ref) ">> hello world")
  (check-equal? (task-commit! (insert ref 0 "x" #:base 1000)) 'stale)
  (commit-as-task! (make-transaction 'workspace (close-change ref) #:base (workspace-version (current-workspace))))
  (check-equal? (task-commit! (insert ref 0 "x" #:base 0)) 'gone))

(test-case "tasks: done, cancelled, ended with their owner, reported when they fail"
  (define seen (box #f))
  (sync (task-done-evt (spawn-task (lambda (w) (set-box! seen (workspace? w))))))
  (check-true (unbox seen))
  (define t (spawn-task (lambda (w) (parameterize-break #f (let loop () (loop))))))
  (task-cancel! t)
  (check-not-false (sync/timeout 2 (task-done-evt t)))
  (define theirs (box #f))
  (define-values (o _s)
    (with-owner 'worker (lambda () (set-box! theirs (spawn-task (lambda (w) (sleep 60)))) (schedule-after 1 (lambda () (error "late"))))))
  (check-true (eventually (lambda () (pair? (reports-about 'worker)))))
  (unload o)
  (check-not-false (sync/timeout 2 (task-done-evt (unbox theirs)))))

(define the-task (box #f))
(define-command (start-and-hang) #:title "Hang" #:help "Starts a task and hangs."
  (set-box! the-task (spawn-task (lambda (w) (sleep 60))))
  (commit! (add ctx "half"))
  (sleep 60))
(test-case "Stop ends the tasks of the run"
  (define ref (open! ""))
  (stopped-result 'start-and-hang ref)
  (check-not-false (sync/timeout 2 (task-done-evt (unbox the-task)))))

(define hook-ran (box 0))
(add-hook! 'kernel-started (lambda () (set-box! hook-ran (add1 (unbox hook-ran)))))

(define-derived letters
  #:compute (lambda (v) (sleep 0.03) (text-value-length v)) #:debounce 20)

(test-case "a derived value follows the text, is no step of undo, and leaves the document unmodified"
  (define ref (open! "abc"))
  (define (letters-now) (text-value-field (workspace-ref (current-workspace) ref) 'letters))
  (check-false (letters-now))
  (start-kernel!)
  (start-kernel!)
  (check-equal? (unbox hook-ran) 1)
  (check-true (eventually (lambda () (eqv? (letters-now) 3))))
  (check-false (document-modified? (workspace-document (current-workspace) ref)))
  (commit-as-task! (insert ref 0 "12"))
  (check-true (eventually (lambda () (eqv? (letters-now) 5))))
  (define-values (undo _r) (history-labels (current-workspace) ref))
  (check-equal? (length undo) 1)
  (commit-as-task! (undo-transaction (current-workspace) ref))
  (check-equal? (text-now ref) "abc")
  (check-true (eventually (lambda () (eqv? (letters-now) 3))))
  ;; Unloaded, the value goes from the documents too.
  (unregister! (entry-id (registry-lookup 'derived 'letters)))
  (check-true (eventually (lambda () (not (letters-now))))))

(test-case "a part's derived value: computed under its limits, and gone with it"
  (define ref (open! "one two"))
  (define (field name) (text-value-field (workspace-ref (current-workspace) ref) name))
  (define started (box #f))
  (define-values (o status)
    (with-part 'counter #:given '((documents read))
      (lambda ()
        (define-derived words #:compute (lambda (v) (length (regexp-match* #rx"[a-z]+" (text-value-string v)))) #:debounce 0)
        (define-derived never #:compute (lambda (v) (set-box! started #t) (parameterize-break #f (let loop () (loop)))) #:debounce 0)
        (define-derived reads #:compute (lambda (v) (call-with-input-file "/etc/hosts" read-line)) #:debounce 0)
        (void))))
  (check-equal? status 'loaded)
  (check-true (eventually (lambda () (and (eqv? (field 'words) 2) (unbox started) (pair? (reports-about 'counter))))))
  (check-false (field 'reads))
  (unload o)
  (check-true (eventually (lambda () (not (field 'words))))))

(test-case "a derived value can be computed in a place"
  (check-equal? (place-apply 'racket/string 'string-trim "  a ") "a")
  (check-exn #rx"string-trim" (lambda () (place-apply 'racket/string 'string-trim 5)))
  (define ref (open! "  b  "))
  (define-derived trimmed #:compute '(racket/string string-trim) #:debounce 0)
  (check-true (eventually (lambda () (equal? (text-value-field (workspace-ref (current-workspace) ref) 'trimmed) "b"))))
  ;; An asker that goes away leaves the pool working (#866).
  (define asker (thread (lambda () (place-apply 'racket/base 'sleep 60))))
  (sleep 0.05)
  (kill-thread asker)
  (check-equal? (place-apply 'racket/base 'add1 1) 2))

(define (told-of-loading) (filter (lambda (r) (regexp-match? #rx"in the background" (report-message r))) (recent-reports 200)))
(test-case "a task that loads a module is reported by name, once; the kernel's own background work loads none (#923)"
  (check-equal? (told-of-loading) '() "all the tasks, timers and derived values above")
  (define late (make-temporary-file "late-~a.rkt"))
  (define later (make-temporary-file "later-~a.rkt"))
  (with-output-to-file later #:exists 'truncate (lambda () (write '(module later '#%kernel))))
  (with-output-to-file late #:exists 'truncate (lambda () (writeln `(module late '#%kernel (#%require (file ,(path->string later)))))))
  (define-values (o _)
    (with-owner 'lazy
      (lambda ()
        (define (load-late) (parameterize ([current-namespace (make-base-empty-namespace)]) (dynamic-require late #f)))
        (sync (task-done-evt (spawn-task (lambda (_w) (load-late)) #:name 'peek))))))
  (define told (told-of-loading))
  (check-equal? (map (lambda (r) (list (owner-id (report-owner r)) (report-subject r) (report-detail r))) told) (list (list 'lazy 'peek late)))
  (unload o)
  (for-each delete-file (list late later)))
