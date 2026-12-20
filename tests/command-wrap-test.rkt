#lang racket/base
;; WRAP (docs/PLAN-2026-12-18-BEYOND-EMACS.md §4, §10): a command redefined, in live code or by an extension,
;; changes what a direct caller runs; an extension can change one named command (wrap-command!), in order of
;; priority, reversibly (gone when it unloads) and visibly (Explain a Command, Show Definition, the Extensions
;; list); a wrap that fails is reported and skipped; a slow one is named (BUDGET's reporter); a direct call of a
;; command with no wraps costs about nothing more than its body.
;; Mostly no GUI: command.rkt and owner.rkt. The help cases need commands.rkt and a hidden window.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string racket/runtime-path
         "../rackmac/command.rkt" "../rackmac/hook.rkt"
         (only-in "../rackmac/api.rkt" [wrap-command! api:wrap-command!])
         (only-in "../rackmac/owner.rkt" make-extension current-extension unload-extension!)
         (only-in "../rackmac/eval.rkt" eval-string load-extension!)
         (prefix-in b: "../rackmac/extension-budget.rkt")
         (only-in "../rackmac/editor.rkt" current-buffer) (only-in "../rackmac/platform.rkt" config-dir)
         (only-in "../rackmac/buffer-api.rkt" buffer-length buffer-substring)
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/ext/text-tools/record-actions.rkt" last-recording replay-step!)
         (only-in "../rackmac/lang-plain-text.rkt")
         "../rackmac/ext/base/commands.rkt")

;; `rackmac/api` must be this very module, as it is for an extension Rackmac loads (tests/init-test.rkt).
(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

(define f (make-main-frame))   ; hidden: show is never called

;; What ran, oldest first. Extensions reach it through the 'cw-log hook (rackmac/api has run-hook).
(define log '())
(define (log! x) (set! log (cons x log)))
(define (log/take!) (begin0 (reverse log) (set! log '())))
(add-hook! 'cw-log log!)

;; Every extension report, newest first, as (list kind who item text).
(define reports '())
(define app-reporter (b:extension-reporter))
(b:set-extension-reporter! (lambda (kind who item text) (set! reports (cons (list kind who item text) reports))))
(define (fresh!) (set! reports '()) (set! log '()) (b:reset-report-throttle!))
(define (reports-of kind) (filter (lambda (r) (eq? (first r) kind)) reports))

(define (loading ext thunk) (parameterize ([current-extension ext]) (thunk)))

;; An extension's file in the config folder's ext/, loaded as Rackmac loads one: line 1 of body is line 3.
(define ext-dir (build-path (config-dir) "ext"))
(make-directory* ext-dir)
;; Each in a folder of its own: a module already declared in the extensions' namespace is not read again.
(define loads 0)
(define (load-ext! file body #:folder [folder #f])
  (set! loads (add1 loads))
  (define d (if folder (build-path ext-dir folder) ext-dir))
  (make-directory* d)
  (define p (build-path d file))
  (display-to-file (string-append "#lang racket/base\n(require rackmac/api)\n" body) p #:exists 'replace)
  (define e (load-extension! p))
  (unless e (error 'load-ext! "~a did not load" file))
  e)

;; ---- redefinition reaches direct callers -------------------------------------------------------

(define-command (cw-live-redef) #:title "Cw Live Redef" (log! 'first) 'first)

(test-case "a command redefined in live code changes what a direct caller runs"
  (fresh!)
  (check-equal? (cw-live-redef) 'first)
  (eval-string "(define-command (cw-live-redef) #:title \"Cw Live Redef\" (run-hook 'cw-log 'live) 'live)")
  (check-equal? (cw-live-redef) 'live "the direct call runs the registry's body, and returns its value")
  (run-command 'cw-live-redef)
  (check-equal? (log/take!) '(first live live)))

(define-command (cw-ext-redef [n (ask-number "N")]) #:title "Cw Ext Redef" (log! (list 'first n)))

(test-case "an extension's redefinition, then its unload, gives the first body back to a direct caller"
  (fresh!)
  (define e (load-ext! "cw-redef.rkt" "(define-command (cw-ext-redef [n (ask-number \"N\")]) (run-hook 'cw-log (list 'second n)))\n"))
  (cw-ext-redef 1)
  (unload-extension! e)
  (cw-ext-redef 2)
  (check-equal? (log/take!) '((second 1) (first 2))))

(test-case "with no registry entry (its extension unloaded) the trampoline runs its own body, with no wraps"
  (fresh!)
  (define e (make-extension "orphan-owner"))
  (define cw-orphan (parameterize ([current-extension e])
                      (define-command (cw-orphan) (log! 'orphan) 'own)
                      cw-orphan))
  (define w (make-extension "orphan-watcher"))
  (loading w (lambda () (wrap-command!* 'cw-orphan (lambda (next) (log! 'wrapped) (next)))))
  (check-equal? (cw-orphan) 'own)
  (check-equal? (log/take!) '(wrapped orphan) "registered: through its wraps")
  (unload-extension! e)
  (check-false (find-command 'cw-orphan))
  (check-equal? (cw-orphan) 'own)
  (check-equal? (log/take!) '(orphan) "unregistered: its own body, and the wrap waiting for the name does not run")
  (unload-extension! w))

;; ---- wraps from extensions ---------------------------------------------------------------------

(define-command (cw-target) #:title "Cw Target" (log! 'body) 'body-value)

(test-case "an extension's wrap runs on run-command and on a direct call; after unload it is gone, another stays"
  (fresh!)
  (define a (load-ext! "deadlines.rkt"
                       (string-append "(declare-extension! #:name \"Deadlines\")\n"
                                      "(wrap-command! 'cw-target (lambda (next) (run-hook 'cw-log 'deadlines) (next)))\n")))
  (define bb (load-ext! "filing.rkt"
                        "(wrap-command! 'cw-target (lambda (next) (run-hook 'cw-log 'filing) (next)) #:priority -1)\n"))
  (run-command 'cw-target)
  (check-equal? (cw-target) 'body-value "a direct call returns the body's value through the wraps")
  (check-equal? (log/take!) '(deadlines filing body deadlines filing body))
  ;; help: one line per wrap, outermost first, with the declared name, the file and the line
  (define text (command-description 'cw-target))
  (check-regexp-match #rx"Changed by Deadlines [(]ext/deadlines[.]rkt, line 4[)]\nChanged by filing [(]ext/filing[.]rkt, line 3[)]\n" text)
  (check-false (regexp-match? #rx"(?i:wrap|advice)" (string-replace text "command-wrap-test.rkt" ""))
               "help says 'changed by', never 'wrap'")
  ;; the Extensions list counts them
  (run-command 'list-extensions)
  (define b (current-buffer))
  (define listing (buffer-substring 0 (buffer-length b) b))
  (check-regexp-match #rx"Deadlines\n[^\n]*\n[^\n]*\n  registered: 0 command[(]s[)], 0 key binding[(]s[)], 0 hook[(]s[)], 0 mode[(]s[)], 1 command change[(]s[)]" listing)
  (unload-extension! a)
  (run-command 'cw-target)
  (check-equal? (log/take!) '(filing body) "Deadlines' wrap is gone, Filing's stays")
  (check-equal? (map car (command-wraps 'cw-target)) '("filing"))
  (unload-extension! bb)
  (check-equal? (command-wraps 'cw-target) '())
  (run-command 'cw-target)
  (check-equal? (log/take!) '(body)))

(test-case "Show Definition of a Command says what changed it, in one echo line"
  (fresh!)
  (define a (load-ext! "deadlines.rkt"
                       (string-append "(declare-extension! #:name \"Deadlines\")\n"
                                      "(wrap-command! 'cw-target (lambda (next) (next)))\n"
                                      "(wrap-command! 'cw-target (lambda (next) (next)) #:priority -5)\n")
                       #:folder "again"))
  (define seen '())
  (define (note! s) (set! seen (cons s seen)))
  (add-hook! 'echo note!)
  (call-with-answers '(cw-target) (lambda () (run-command 'show-command-definition)))
  (remove-hook! 'echo note!)
  (check-regexp-match #rx"command-wrap-test[.]rkt$" (path->string (send (current-buffer) get-path)) "the command's own definition opens")
  (check-not-false (member "Also changed by Deadlines (ext/again/deadlines.rkt, line 4) and 1 more; Explain a Command lists every change." seen))
  (unload-extension! a)
  (set! seen '())
  (add-hook! 'echo note!)
  (call-with-answers '(cw-target) (lambda () (run-command 'show-command-definition)))
  (remove-hook! 'echo note!)
  (check-false (for/or ([s seen]) (regexp-match? #rx"Also changed" s)) "nothing more is said with no change"))

(test-case "a wrap survives the command's redefinition and the redefiner's unload"
  (fresh!)
  (define w (make-extension "watcher"))
  (loading w (lambda () (wrap-command!* 'cw-target (lambda (next) (log! 'watched) (next)))))
  (define r (load-ext! "cw-redef-target.rkt" "(define-command (cw-target) (run-hook 'cw-log 'redefined))\n"))
  (cw-target)
  (unload-extension! r)
  (cw-target)
  (check-equal? (log/take!) '(watched redefined watched body))
  (unload-extension! w))

;; ---- order, stopping, arguments -----------------------------------------------------------------

(define-command (cw-order) (log! 'body))

(test-case "higher priority is outermost; at equal priority the wrap added last is"
  (fresh!)
  (define e (make-extension "order"))
  (loading e (lambda ()
               (wrap-command!* 'cw-order (lambda (next) (log! 'p0-first) (next)))
               (wrap-command!* 'cw-order (lambda (next) (log! 'p5) (next)) #:priority 5)
               (wrap-command!* 'cw-order (lambda (next) (log! 'p0-second) (next)))
               (wrap-command!* 'cw-order (lambda (next) (log! 'p-3) (next)) #:priority -3)))
  (run-command 'cw-order)
  (check-equal? (log/take!) '(p5 p0-second p0-first p-3 body))
  (check-equal? (map cadr (command-wraps 'cw-order)) '(5 0 0 -3) "command-wraps lists them outermost first")
  (unload-extension! e))

(test-case "a wrap that does not call next stops the command"
  (fresh!)
  (define e (make-extension "stopper"))
  (loading e (lambda () (wrap-command!* 'cw-order (lambda (next) (log! 'stopped) 'no))))
  (check-equal? (cw-order) 'no)
  (run-command 'cw-order)
  (check-equal? (log/take!) '(stopped stopped))
  (unload-extension! e))

(define current-selection "sel")
(define-command (cw-args [n (ask-number "N")] [sel (the-selection)]) #:title "Cw Args" (log! (list n sel)))

(test-case "a wrap sees the filled values, may change them, and a recorded step replays through it"
  (fresh!)
  (set-selection-reader! (lambda () current-selection))
  (define e (make-extension "doubler"))
  (loading e (lambda () (wrap-command!* 'cw-args (lambda (next n sel) (log! (list 'saw n sel)) (next (* 2 n) sel)))))
  (call-with-answers '(3) (lambda () (run-command 'cw-args)))
  (check-equal? (log/take!) '((saw 3 "sel") (6 "sel")))
  (run-command 'start-recording)
  (run-command 'cw-args 4)
  (run-command 'stop-recording)
  (check-equal? (last-recording) '((run cw-args 4)) "the step stores the asked value, not what the wrap passed on")
  (set! log '())
  (replay-step! (car (last-recording)))
  (check-equal? (log/take!) '((saw 4 "sel") (8 "sel")) "the replay runs the wrap again")
  (unload-extension! e)
  (set-selection-reader! #f))

(test-case "the API takes a wrap of any arity but none: (lambda (next a b) ...) is valid, (lambda () ...) is not"
  (fresh!)
  (define-command (cw-two [a (ask-number "A")] [bb (ask-number "B")]) (log! (list a bb)))
  (define e (make-extension "two"))
  (loading e (lambda () (api:wrap-command! 'cw-two (lambda (next a bb) (next bb a)) #:name 'swap)))
  (run-command 'cw-two 1 2)
  (check-equal? (log/take!) '((2 1)))
  (check-exn #rx"wrap-command!: contract violation.*a function taking next.*blaming: [^\n]*command-wrap-test[.]rkt"
             (lambda () (api:wrap-command! 'cw-two (lambda () 'never))))
  (check-exn #rx"contract violation" (lambda () (api:wrap-command! "cw-two" (lambda (next) (next)))))
  (check-exn #rx"contract violation" (lambda () (api:wrap-command! 'cw-two (lambda (next) (next)) #:priority 'high)))
  ;; a wrap of the wrong arity for its command fails when it runs: reported and skipped
  (loading e (lambda () (api:wrap-command! 'cw-order (lambda (next a bb) (next)) #:name 'wrong)))
  (run-command 'cw-order)
  (check-equal? (log/take!) '(body))
  (check-equal? (length (reports-of 'error)) 1)
  (unload-extension! e))

;; ---- a wrap that fails ---------------------------------------------------------------------------

(define-command (cw-fail [n (ask-number "N")]) #:title "Cw Fail" (log! (list 'body n)) (* 10 n))

(test-case "raised before next: reported and skipped, the rest runs once with the original arguments"
  (fresh!)
  (define e (make-extension "breaker"))
  (loading e (lambda () (wrap-command!* 'cw-fail (lambda (next n) (error 'oops "before") (next 99)))))
  (check-equal? (cw-fail 1) 10)
  (check-equal? (log/take!) '((body 1)))
  (check-equal? (length (reports-of 'error)) 1)
  (define r (first (reports-of 'error)))
  (check-equal? (second r) "breaker")
  (check-equal? (third r) "wrap cw-fail")
  (check-regexp-match #rx"^breaker: its change to Cw Fail failed and was skipped: oops: before$" (fourth r))
  (unload-extension! e))

(test-case "raised after next returned: next's result is the result, the body is not run again"
  (fresh!)
  (define e (make-extension "late-breaker"))
  (loading e (lambda () (wrap-command!* 'cw-fail (lambda (next n) (next n) (error 'oops "after")))))
  (check-equal? (cw-fail 2) 20)
  (check-equal? (log/take!) '((body 2)))
  (check-equal? (length (reports-of 'error)) 1)
  (unload-extension! e))

(define-command (cw-body-fails) (log! 'body) (error 'cw-body-fails "the body's own failure"))

(test-case "raised inside next: passes through untouched, even caught and re-raised, and the wrap is not blamed"
  (fresh!)
  (define e (make-extension "innocent"))
  (loading e (lambda ()
               (wrap-command!* 'cw-body-fails (lambda (next) (next)) #:name 'plain)
               (wrap-command!* 'cw-body-fails (lambda (next) (with-handlers ([exn:fail? raise]) (next))) #:name 'reraise)
               (wrap-command!* 'cw-body-fails (lambda (next) (with-handlers ([exn:fail? (lambda (_) (error 'mine "other"))]) (next)))
                               #:name 'replaces)))
  (check-exn #rx"^cw-body-fails: the body's own failure$" (lambda () (run-command 'cw-body-fails)))
  (check-exn #rx"^cw-body-fails: the body's own failure$" (lambda () (cw-body-fails)))
  (check-equal? (log/take!) '(body body) "the body ran once each time")
  (check-equal? (reports-of 'error) '() "no wrap is blamed")
  (unload-extension! e))

(define-command (cw-cancels) (log! 'body) (cancel-command!))

(test-case "a cancel passes through every wrap; the outermost run-command still runs after-command"
  (fresh!)
  (define e (make-extension "canceller"))
  (define afters '())
  (define (after! name) (when (memq name '(cw-cancels cw-order)) (set! afters (cons name afters))))
  (add-hook! 'after-command after!)
  (loading e (lambda ()
               (wrap-command!* 'cw-cancels (lambda (next) (log! 'outer) (next) (log! 'never)))
               (wrap-command!* 'cw-order (lambda (next) (log! 'cancel-here) (cancel-command!)))))
  (run-command 'cw-cancels)
  (run-command 'cw-order)
  (remove-hook! 'after-command after!)
  (check-equal? (log/take!) '(outer body cancel-here))
  (check-equal? (reverse afters) '(cw-cancels cw-order)
                "after-command ran once for each, whether the body or a wrap cancelled")
  (check-equal? (reports-of 'error) '() "a cancel is not a failure")
  (unload-extension! e))

(test-case "a built-in's failing wrap goes to report-error!, not the extension reporter"
  (fresh!)
  (define errs '())
  (parameterize ([error-reporter (lambda (who e) (set! errs (cons who errs)))])
    (wrap-command!* 'cw-fail (lambda (next n) (error 'oops "built-in")) #:name 'cw-builtin-fails)
    (check-equal? (cw-fail 3) 30))
  (check-equal? errs '(cw-fail))
  (check-equal? (reports-of 'error) '())
  ;; no unwrap-command!: re-wrapping with the same #:name replaces it, here with one that passes through
  (wrap-command!* 'cw-fail (lambda (next n) (next n)) #:name 'cw-builtin-fails)
  (check-equal? (length (command-wraps 'cw-fail)) 1))

;; ---- where the wraps run in run-command (the lead's addition to point 8) ---------------------------

(define-command (cw-inner) #:title "Cw Inner" (log! 'inner))
(define-command (cw-outer-body) (log! 'outer-body) (run-command 'cw-inner))

(test-case "a wrap's own run-command calls are nested ones, as a body's are: not recorded, recent the same way"
  (fresh!)
  (define e (make-extension "caller"))
  (loading e (lambda () (wrap-command!* 'cw-order (lambda (next) (run-command 'cw-inner) (next)))))
  (run-command 'start-recording)
  (run-command 'cw-order)
  (run-command 'stop-recording)
  (check-equal? (last-recording) '(cw-order) "one step: the wrap's call is not recorded again")
  (check-equal? (log/take!) '(inner body))
  (define via-wrap (take (recent-commands) 3))
  (define via-wrap-last (last-command-run))
  (run-command 'cw-outer-body)
  (check-equal? (log/take!) '(outer-body inner))
  (check-equal? (list (take (recent-commands) 2) (last-command-run))
                (list '(cw-outer-body cw-inner) 'cw-outer-body))
  (check-equal? (list via-wrap via-wrap-last) (list '(stop-recording cw-order cw-inner) 'stop-recording)
                "the wrap's nested call is noted as a body's is, before the command that ran it")
  (unload-extension! e))

(test-case "asking comes before any wrap: a command cancelled while asked runs no wrap and no before-command"
  (fresh!)
  (define e (make-extension "asker"))
  (define befores 0)
  (define (before! name) (when (eq? name 'cw-args) (set! befores (add1 befores))))
  (add-hook! 'before-command before!)
  (loading e (lambda () (wrap-command!* 'cw-args (lambda (next n sel) (log! 'wrapped) (next n sel)))))
  (call-with-answers '(#f) (lambda () (run-command 'cw-args)))
  (remove-hook! 'before-command before!)
  (check-equal? (log/take!) '())
  (check-equal? befores 0)
  (unload-extension! e))

;; ---- before the command exists; identity ---------------------------------------------------------

(test-case "a wrap added before its command is defined applies once the command is"
  (fresh!)
  (define e (make-extension "early"))
  (loading e (lambda () (wrap-command!* 'cw-later (lambda (next) (log! 'early) (next)))))
  (check-false (find-command 'cw-later))
  (register-command! 'cw-later (lambda () (log! 'later)))
  (run-command 'cw-later)
  (check-equal? (log/take!) '(early later))
  (unload-extension! e))

(test-case "re-wrapping with the same #:name replaces the wrap, in its place; live code does the same"
  (fresh!)
  (define e (make-extension "renamer"))
  (loading e (lambda ()
               (wrap-command!* 'cw-order (lambda (next) (log! 'a1) (next)) #:name 'a)
               (wrap-command!* 'cw-order (lambda (next) (log! 'b) (next)))
               (wrap-command!* 'cw-order (lambda (next) (log! 'a2) (next)) #:name 'a)))
  (run-command 'cw-order)
  (check-equal? (log/take!) '(b a2 body) "a2 took a1's place, inside b")
  (unload-extension! e)
  (eval-string "(wrap-command! 'cw-order (lambda (next) (run-hook 'cw-log 'live-1) (next)) #:name 'live-check)")
  (eval-string "(wrap-command! 'cw-order (lambda (next) (run-hook 'cw-log 'live-2) (next)) #:name 'live-check)")
  (run-command 'cw-order)
  (check-equal? (log/take!) '(live-2 body) "evaluating it again replaced it")
  (check-regexp-match #rx"\nChanged by live code\n" (command-description 'cw-order) "a typed form has no file")
  (wrap-command!* 'cw-order (lambda (next) (next)) #:name 'live-check)   ; leave it harmless (there is no unwrap)
  (void))

;; ---- BUDGET ----------------------------------------------------------------------------------------

(define-command (cw-slow-body) (sleep 0.05))

(test-case "an extension's slow wrap is named once over two runs; a fast wrap round a slow body is not; a built-in's is not"
  (fresh!)
  (define slow (make-extension "slowpoke"))
  (loading slow (lambda () (wrap-command!* 'cw-order (lambda (next) (sleep 0.05) (next)))))
  (run-command 'cw-order)
  (run-command 'cw-order)
  (check-equal? (log/take!) '(body body) "nothing is stopped")
  (check-equal? (length (reports-of 'slow)) 1)
  (define r (first (reports-of 'slow)))
  (check-equal? (second r) "slowpoke")
  (check-equal? (third r) "wrap cw-order")
  (check-regexp-match #rx"^slowpoke: its change to Cw Order took [0-9.]+ ms [(]the budget is 4[.]0 ms[)], so Rackmac waits for it[.]$" (fourth r))
  (unload-extension! slow)
  (fresh!)
  (define fast (make-extension "quick"))
  (loading fast (lambda () (wrap-command!* 'cw-slow-body (lambda (next) (next)))))
  (run-command 'cw-slow-body)
  (check-equal? (reports-of 'slow) '() "the time inside next is the body's, not the wrap's")
  (unload-extension! fast)
  (fresh!)
  (wrap-command!* 'cw-slow-body (lambda (next) (sleep 0.05) (next)) #:name 'cw-builtin-slow)
  (run-command 'cw-slow-body)
  (check-equal? (reports-of 'slow) '() "a built-in's wrap is not timed")
  (wrap-command!* 'cw-slow-body (lambda (next) (next)) #:name 'cw-builtin-slow))

;; ---- the cost ----------------------------------------------------------------------------------------

(define k 0)
(define-command (cw-fast) (set! k (add1 k)))

(test-case "a direct call of a command with no wraps costs under 1 µs more than its body (median of 41 rounds)"
  (define body (command-proc (find-command 'cw-fast)))
  (define n 20000)
  (define (round-diff)
    (define t0 (b:monotonic-ms))
    (for ([i (in-range n)]) (body))
    (define t1 (b:monotonic-ms))
    (for ([i (in-range n)]) (cw-fast))
    (define t2 (b:monotonic-ms))
    (/ (- (- t2 t1) (- t1 t0)) n))   ; ms per call
  (for ([i 3]) (round-diff))   ; warm up
  (define diffs (sort (for/list ([i 41]) (round-diff)) <))
  (define median (list-ref diffs 20))
  (check-true (< median 0.001) (format "median extra cost ~a µs a call" (* 1000.0 median)))
  (check-equal? k (* n 2 44)))

(b:set-extension-reporter! app-reporter)
