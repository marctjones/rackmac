#lang racket/base
;; The loop, Stop with rollback, limits and tasks (#885, #886).
(require rackunit racket/file racket/list "../main.rkt" (only-in "../private/ambient.rkt" clock-go-on! clock-left clock-worked make-clock) (only-in ffi/unsafe get-ffi-obj _fun _uint64) (only-in "../part/text.rkt" text-change) "support.rkt")

(define (add ctx s) (void (insert! (context-document ctx) 0 s)))

(define-command (loop-politely) #:title "Loop" #:help "Commits, then never ends."
  (add ctx "half")
  (let loop () (sleep 0.01) (loop)))
(define-command (loop-stubbornly) #:title "Loop Hard" #:help "Commits, then never ends, and cannot be broken."
  (add ctx "half")
  (parameterize-break #f (let loop () (loop))))
(define-command (swallow) #:title "Swallow" #:help "Catches a break and goes on."
  (add ctx "half")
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
  (check-not-false (sync/timeout 30 t))
  (unbox result))

(for ([name '(loop-politely loop-stubbornly swallow)])
  (test-case (format "Stop ends ~a, and the document is as it was" name)
    (define ref (open! "whole"))
    (context-on ref)
    (define runs (map run-id (recent-runs 3)))
    (check-equal? (stopped-result name ref) 'stopped)
    (check-equal? (text-now ref) "whole")
    (check-equal? (undo-steps ref) '())
    (check-equal? (map run-id (recent-runs 3)) runs)
    (check-equal? (report-level (first (recent-reports 1))) 'stopped)
    ;; The loop goes on, and undo with it.
    (check-equal? (run-command 'type (context-on ref) #:arguments '("a ")) 'done)
    (check-equal? (text-now ref) "a whole")
    (undo! ref)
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

(define-hook time-passes #:doc "For a test.")
;; Threads that never rest take turns with the part, as other programs do on a busy computer.
(define (beside-busy-threads thunk [how-many 4])
  (define others (for/list ([_ how-many]) (thread (lambda () (work +inf.0)))))   ; the same loop, since Racket gives turns by steps and not by time
  (dynamic-wind void thunk (lambda () (for-each kill-thread others))))
(define (work ms)
  (define (worked) (current-process-milliseconds (current-thread)))
  (define end (+ (worked) ms))
  (let loop () (when (< (worked) end) (loop))))
;; By the clock that the limits go by. On Windows that one moves in steps of up to 16 ms, so by another a limit can seem to have come early.
(define (ms-of thunk)
  (define start (awake-ms))
  (thunk)
  (- (awake-ms) start))

(test-case "a part's call has its time for its own work, and not for what others did meanwhile; one that waits is ended as well"
  (define do (box void))
  (define-values (o status)   ; its callbacks may take 100 ms
    (with-part 'patient #:given '((wrap (hook time-passes))) (lambda () (add-hook! 'time-passes (lambda () ((unbox do)))))))
  (check-equal? status 'loaded)
  (define (said-of proc)
    (set-box! do proc)
    (define before (length (reports-about 'patient)))
    (define ms (ms-of (lambda () (run-hook 'time-passes))))
    (define new (length (reports-about 'patient)))
    (cons ms (for/list ([r (in-list (reports-about 'patient))] [_ (in-range (- new before))] #:when (eq? 'error (report-level r))) (report-message r))))
  (define worked (beside-busy-threads (lambda () (said-of (lambda () (work 60)))) 2))   ; beside four, a slow computer gave it 30 ms of work in the 1000 it may last
  (check-equal? (cdr worked) '())
  (check-true (> (car worked) 100) "it took longer than it may work")
  (check-equal? (cdr (beside-busy-threads (lambda () (said-of (lambda () (work +inf.0)))) 1)) '("stopped after 100 ms"))   ; beside four, a slow computer gave it 92 ms of work in the 1000 it may last
  (define waited (said-of (lambda () (semaphore-wait (make-semaphore)))))
  (check-regexp-match #rx"^stopped after 1000 ms, of which it worked [0-9]$" (cadr waited))
  (check-true (<= 1000 (car waited) 5000))
  (check-false (turned-off? 'patient))
  (check-regexp-match #rx"^stopped after 1000 ms, of which it worked [0-9]$" (last (said-of (lambda () (sleep 60)))) "before it was turned off")
  (check-true (turned-off? 'patient)))

(test-case "tasks on ordinary threads take one thread's turns together, however many there are"     ; or a letter waits for each of them (#1085)
  (define (ms-beside how-many)
    (define tasks (for/list ([_ how-many]) (spawn-task #:name 'busy #:parallel? #f (lambda (_w) (work +inf.0)))))
    (sleep 0.05)
    (begin0 (ms-of (lambda () (work 100)))
            (for-each task-cancel! tasks)
            (for ([t tasks]) (sync (task-done-evt t)))))
  (define-values (one eight) (values (ms-beside 1) (ms-beside 8)))
  (check-true (< eight (* 3 one)) (format "beside eight ~a ms, beside one ~a" eight one)))

(test-case "time limits go by a clock that stands still while the computer sleeps"   ; a test cannot put it to sleep: it asks which clock is read
  (define passed (ms-of (lambda () (define start (awake-ms)) (sync (awake-alarm-evt 100)) (check-true (>= (- (awake-ms) start) 100)))))
  (check-true (<= 99 passed 5000))
  (check-not-false (sync/timeout 0 (awake-alarm-evt 0)))
  (when (eq? 'macosx (system-type))
    (define mach-absolute-time (get-ffi-obj "mach_absolute_time" #f (_fun -> _uint64)))   ; documented to stand still
    (define per-tick (/ (awake-ms) (mach-absolute-time)))
    (sleep 0.05)
    (check-= (/ (awake-ms) (mach-absolute-time)) per-tick (* per-tick 1e-6))))

(test-case "what a service does has the time of a command, since a command asked for it"   ; 400 ms here (support.rkt)
  (define-values (o status) (with-part 'worker void))
  (check-equal? status 'loaded)
  (check-not-exn (lambda () (call-as-owner o (lambda () (work 250)) #:role 'service)))
  (check-exn #rx"stopped after 100 ms" (lambda () (call-as-owner o (lambda () (work +inf.0)))))
  (check-exn #rx"stopped after 400 ms" (lambda () (call-as-owner o (lambda () (work +inf.0)) #:role 'service))))

(test-case "a part's command that is stopped ends at once"
  (define ref (open! ""))
  (define-values (o _s)
    (with-part 'spinner2 #:given '((documents read) (documents change)) #:limits (limits (* 64 1024 1024) 100 60000 5000)
      (lambda ()
        (register! 'command 'spin2 (make-command 'spin2 (lambda (ctx) (add ctx "half") (parameterize-break #f (let loop () (loop)))) #:title "Spin" #:help "Spins.")))))
  ;; Its own time is a minute, so it is Stop that ended it. How fast is measured elsewhere, and is no test.
  (check-equal? (stopped-result 'spin2 ref) 'stopped)
  (check-equal? (text-now ref) "")
  (unload o))

(test-case "a part that catches the break of Stop is ended all the same, and it counts as no failure of the part"
  (define ref (open! ""))
  (define-values (o _s)
    (with-part 'catcher #:given '((documents read) (documents change)) #:limits (limits (* 64 1024 1024) 100 60000 5000)
      (lambda ()
        (register! 'command 'catch
                   (make-command 'catch #:title "Catch" #:help "Goes on after a break."
                                 (lambda (ctx)
                                   (add ctx "half")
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
  (define-values (base before) (values (version-now ref) (document-record-value (workspace-document (current-workspace) ref))))
  (define (commit! base) (call-service 'documents 'commit-one ref base (text-change before '((5 5 " world"))) (hasheq)))
  (insert! ref 0 ">> ")
  (check-not-false (commit! base))
  (check-equal? (text-now ref) ">> hello world")
  (check-false (commit! 1000))
  (close! ref)
  (check-exn #rx"not open" (lambda () (commit! 0))))

(test-case "tasks: done, cancelled, ended with their owner, reported when they fail"
  (define seen (box #f))
  (sync (task-done-evt (spawn-task (lambda (w) (set-box! seen (workspace? w))))))
  (check-true (unbox seen))
  (define t (spawn-task (lambda (w) (parameterize-break #f (let loop () (loop))))))
  (task-cancel! t)
  (check-not-false (sync/timeout 30 (task-done-evt t)))
  (define theirs (box #f))
  (define-values (o _s)
    (with-owner 'worker (lambda () (set-box! theirs (spawn-task (lambda (w) (sleep 60)))) (schedule-after 1 (lambda () (error "late"))))))
  (check-true (eventually (lambda () (pair? (reports-about 'worker)))))
  (unload o)
  (check-not-false (sync/timeout 30 (task-done-evt (unbox theirs)))))

(define the-task (box #f))
(define-command (start-and-hang) #:title "Hang" #:help "Starts a task and hangs."
  (set-box! the-task (spawn-task (lambda (w) (sleep 60))))
  (add ctx "half")
  (sleep 60))
(test-case "Stop ends the tasks of the run"
  (define ref (open! ""))
  (stopped-result 'start-and-hang ref)
  (check-not-false (sync/timeout 30 (task-done-evt (unbox the-task)))))

(define hook-ran (box 0))
(add-hook! 'kernel-started (lambda () (set-box! hook-ran (add1 (unbox hook-ran)))))
(test-case "the kernel starts once"
  (start-kernel!)
  (start-kernel!)
  (check-equal? (unbox hook-ran) 1))


(test-case "work can be done in a place"
  (check-equal? (place-apply 'racket/string 'string-trim "  a ") "a")
  (check-exn #rx"string-trim" (lambda () (place-apply 'racket/string 'string-trim 5)))
  ;; An asker that goes away leaves the pool working (#866).
  (define asker (thread (lambda () (place-apply 'racket/base 'sleep 60))))
  (sleep 0.05)
  (kill-thread asker)
  (check-equal? (place-apply 'racket/base 'add1 1) 2))

(define (told-of-loading) (filter (lambda (r) (regexp-match? #rx"in the background" (report-message r))) (recent-reports 200)))
(test-case "a task that loads a module is reported by name, once; the kernel's own background work loads none (#923)"
  (check-equal? (told-of-loading) '() "all the tasks and timers above")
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

;; One in a large program takes longer than a callback has, whoever happens to be called then (#1023).
(test-case "a collection of memory is nobody's work, however long it takes"
  (define c (make-clock 100))
  (define kept (build-list 1000000 (lambda (i) (make-vector 3 i))))
  (define before (current-gc-milliseconds))
  (clock-go-on! c)
  (let again () (collect-garbage) (when (< (- (current-gc-milliseconds) before) 400) (again)))
  (check-true (> (clock-left c) 0) (format "it counts as ~a ms of work" (clock-worked c)))
  (check-equal? (length kept) 1000000))
