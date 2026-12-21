#lang racket/base
;; Named hooks. A failing hook function is reported and skipped, never propagated,
;; so one broken extension cannot take the editor down. A function an extension added is timed
;; and, if it took longer than the budget, named by its extension (extension-budget.rkt, once per
;; extension, hook and interval); built-in functions are not timed. Nothing is stopped or limited.
(require racket/list "owner.rkt" "extension-budget.rkt")
(provide add-hook! remove-hook! run-hook error-reporter report-error! launch-points failed-launch-handlers hook-contributors
         set-launch-rank! hook-entry-count
         run-launch-point! launch-points-passed run-passed-launch-points! launch-finished? set-launch-finished!)
(module+ for-tests (provide run-launch-handlers-of forget-launch!))

;; who: the extension loading when the function was added (its name, as a string), or #f for a built-in.
;; ext: that extension's record, or #f. seq: when it was added (a count), for the launch points' order.
(struct hook-entry (priority proc who ext seq))
(define next-seq 0)

;; The launch points (fast-path rule 5; hook-names.rkt). A function on one runs with its own extension current and
;; under its custodian, so what it adds (hooks, keys, threads, timers: most enable-* functions start them only when
;; run) is that extension's and goes when it unloads. Other hooks run as before (no parameterize per keystroke).
(define launch-points '(launch-enable launch-before-extensions launch-documents-opened))
;; A launch-point function that raised: (list extension-name hook message), oldest first. Launch goes on; the
;; hook launch-handler-failed tells a banner (Safety's) which extension it was.
(define failed-handlers '())
(define (failed-launch-handlers) failed-handlers)
(define hooks (make-hasheq))   ; name -> list of hook-entry, highest priority first

(define error-reporter
  (make-parameter
   (lambda (who e)
     (eprintf "~a: ~a\n" who (if (exn? e) (exn-message e) e)))))

(define (report-error! who e) ((error-reporter) who e))

(define (loading-extension-name)
  (define e (current-extension))
  (and e (let ([n (extension-name e)]) (if (string? n) n (format "~a" n)))))

(define (add-hook! name proc #:priority [priority 0])
  (define others (filter (lambda (p) (not (eq? (hook-entry-proc p) proc))) (hash-ref hooks name '())))
  (set! next-seq (add1 next-seq))
  (hash-set! hooks name (sort (cons (hook-entry priority proc (loading-extension-name) (current-extension) next-seq) others)
                              > #:key hook-entry-priority))
  (register-undo! 'hook (lambda () (remove-hook! name proc))))

;; Who added a function to hook NAME, in the order they run: (list who priority) each, who an extension's name or #f
;; (Rackmac's own). Read-only, for "What does this do?" (describe.rkt, A4).
(define (hook-contributors name)
  (for/list ([e (in-list (hash-ref hooks name '()))]) (list (hook-entry-who e) (hook-entry-priority e))))

;; How many functions are on all hooks: read-only, for migration-test's F6 (a registry back at its count).
(define (hook-entry-count) (for/sum ([l (in-hash-values hooks)]) (length l)))

(define (remove-hook! name proc)
  (hash-set! hooks name (filter (lambda (p) (not (eq? (hook-entry-proc p) proc))) (hash-ref hooks name '()))))

(define (run-hook name . args)
  (if (memq name launch-points)
      (for ([p (in-list (launch-order (hash-ref hooks name '())))]) (run-launch-entry name p args))
      (run-entries name args)))

;; A launch point's functions run in their extensions' load order (hook-names.rkt), then in the order they were added;
;; the core's own (no extension) first. add-hook!'s list is newest first at equal priority, so it is sorted here, at
;; launch, and not in add-hook! or run-hook (the keystroke path). The rank is the extension's place in the loader's
;; load order, given by eval.rkt (set-launch-rank!); hook.rkt cannot require the loader.
(define launch-rank (lambda (e) 0))
(define (set-launch-rank! f) (set! launch-rank f))
(define (launch-order entries)
  (define (key p) (let ([e (hook-entry-ext p)]) (if e (add1 (launch-rank e)) 0)))
  (sort entries (lambda (a b)
                  (define ka (key a))
                  (define kb (key b))
                  (or (< ka kb) (and (= ka kb) (< (hook-entry-seq a) (hook-entry-seq b)))))))

;; Tests run no launch point; an F6 test that must run one extension's launch functions before unloading it calls this
;; (tests/with-builtin-extensions.rkt re-exports it): the functions extension `who` (its name) added to `name`, as
;; main runs them (its extension current, its custodian, failures recorded, timed).
(define (run-launch-handlers-of who name . args)
  (define want (if (symbol? who) (symbol->string who) who))
  (for ([p (in-list (launch-order (hash-ref hooks name '())))] #:when (equal? (hook-entry-who p) want))
    (run-launch-entry name p args)))

(define (run-launch-entry name p args)
  (define e (hook-entry-ext p))
  (unless (and e (not (extension-loaded? e)))            ; an unloaded extension's entry is already removed
    (with-handlers ([exn:fail? (lambda (x)
                                 (define who (or (hook-entry-who p) "the core"))
                                 (set! failed-handlers (append failed-handlers (list (list who name (exn-message x)))))
                                 (report-error! name x)
                                 (run-hook 'launch-handler-failed who name (exn-message x)))])
      (define who (hook-entry-who p))
      (define t0 (and who (monotonic-ms)))
      (parameterize ([current-extension e]
                     [current-custodian (or (and e (extension-custodian e)) (current-custodian))])
        (apply (hook-entry-proc p) args))
      ;; timed as every extension's hook function is: launch is where the 50 ms budget is spent
      (when who (report-slow-hook-function! who name (- (monotonic-ms) t0))))))

;; ---- the real launch: points passed, and "launch finished" ----------------------------------------------------------
;; app.rkt's main runs each launch point through run-launch-point!, which records it (with its arguments) once it has
;; run. An extension loaded after a point has passed (a reload, Reload Extensions, a late load) has its functions for
;; the passed points run right after it loads, in point order (eval.rkt's load-extension! calls
;; run-passed-launch-points!), so a reloaded clipboard-history is enabled again. Only the real launch records: a plain
;; run-hook of a launch point (a test) records nothing. Both facts are the core's: no reload resets them.
(define passed '())   ; (cons point args), in the order they passed
(define (launch-points-passed) (map car passed))
(define (run-launch-point! name . args)
  (unless (memq name launch-points) (raise-argument-error 'run-launch-point! "a launch point" name))
  (apply run-hook name args)
  (unless (assq name passed) (set! passed (append passed (list (cons name args))))))
(define (run-passed-launch-points! e)
  (for* ([pa (in-list passed)]
         [p (in-list (launch-order (hash-ref hooks (car pa) '())))] #:when (eq? (hook-entry-ext p) e))
    (run-launch-entry (car pa) p (cdr pa))))

;; #t once main has run launch-documents-opened for the first time (app.rkt calls set-launch-finished! right after it).
;; Never reset. A feature that must act only at the real launch (restore the session, skip the start screen) checks
;; it: its own flag would start over when its extension reloads, and the re-run above runs its function again.
(define finished? #f)
(define (launch-finished?) finished?)
(define (set-launch-finished!) (set! finished? #t))

;; Tests only: as if no launch had happened.
(define (forget-launch!) (set! passed '()) (set! finished? #f))

(define (run-entries name args)
  (for ([p (in-list (hash-ref hooks name '()))])
    (define who (hook-entry-who p))
    (define t0 (and who (monotonic-ms)))
    (with-handlers ([exn:fail? (lambda (e) (report-error! name e))])
      (apply (hook-entry-proc p) args))
    (when who (report-slow-hook-function! who name (- (monotonic-ms) t0)))))
