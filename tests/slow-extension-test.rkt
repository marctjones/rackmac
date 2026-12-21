#lang racket/base
;; Stage A3, "typing never waits" (docs/PLAN-2026-12-20-BETTER-EMACS.md §7; decisions §8 point 2): a callback that
;; holds typing up (over blocking-ms) is a strike against its extension. The person is offered Turn Off Extension;
;; a person's own extension is turned off for the session at its third strike; a built-in is only offered.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/path racket/runtime-path racket/list
         "../rackmac/command.rkt" "../rackmac/eval.rkt" "../rackmac/owner.rkt" "../rackmac/hook.rkt"
         "../rackmac/extension-budget.rkt" (submod "../rackmac/extension-budget.rkt" for-loader)
         (only-in "../rackmac/loader-info.rkt" turn-off-extension! builtin-extension?))

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))   ; #lang rackmac

(define home (make-temporary-file "rackmac-home~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define (write! rel . lines)
  (define p (build-path home rel))
  (make-directory* (path-only p))
  (display-to-file (apply string-append lines) p #:exists 'truncate))

;; What the person is told, kind and text.
;; Set after each load: buffer-api.rkt installs the app's reporter when a built-in first loads it.
(define told '())
(define (listen!) (set-extension-reporter! (lambda (kind who item text) (set! told (cons (list kind who text) told)))))

(define (loaded? name) (and (findf (lambda (e) (equal? (extension-name e) name)) (loaded-extensions)) #t))

(write! "ext/sluggish.rkt"
        "#lang rackmac\n"
        "(declare-hook! 'sluggish-probe '() \"a probe hook\")\n"
        "(add-hook! 'sluggish-probe (lambda () (sleep 0.08)))\n"
        "(define-command (sluggish-cmd) #:menu #f (void))\n")

(test-case "a person's extension that holds typing up three times is turned off for the session"
  (reset-slow-strikes!) (reset-report-throttle!) (set! told '())
  (load-init!) (listen!)
  (check-true (loaded? "sluggish"))
  (run-hook 'sluggish-probe)
  (check-equal? (slow-strikes "sluggish") 1)
  (check-not-false (assq 'blocked told) "the first time, Turn Off Extension is offered")
  (check-regexp-match #rx"Turn Off Extension" (caddr (assq 'blocked told)))
  (check-true (loaded? "sluggish") "and it stays loaded")
  (run-hook 'sluggish-probe)
  (run-hook 'sluggish-probe)
  (check-false (loaded? "sluggish") "the third time, it is off")
  (check-false (find-command 'sluggish-cmd) "with everything it registered")
  (check-regexp-match #rx"is off until Rackmac restarts" (caddr (assq 'turned-off told)))
  (load-init!)
  (check-true (loaded? "sluggish") "Reload Extensions brings it back"))

(test-case "a fast callback is no strike, and a slow one under blocking-ms is only named"
  (reset-slow-strikes!)
  (report-extension-problem! #:ms 10.0 'slow "quick" "hook x" "slow but not blocking")
  (check-equal? (slow-strikes "quick") 0)
  (report-extension-problem! #:ms 120.0 'slow "quick" "hook x" "blocking")
  (check-equal? (slow-strikes "quick") 1))

(test-case "a built-in is offered, never turned off by itself"
  (define b (car (builtin-extension-names)))
  (check-true (builtin-extension? b))
  (reset-slow-strikes!) (reset-report-throttle!) (set! told '())
  (load-init!) (listen!)
  (define before (loaded? b))
  (for ([_ 4]) (report-extension-problem! #:ms 200.0 'slow b "hook y" "blocking"))
  (check-equal? (slow-strikes b) 4)
  (check-equal? (loaded? b) before "still as it was")
  (check-false (assq 'turned-off told))
  (check-not-false (assq 'blocked told) "but offered"))

(test-case "Turn Off Extension: by name; #f for one not loaded"
  (load-init!)
  (check-true (turn-off-extension! "sluggish"))
  (check-false (loaded? "sluggish"))
  (check-false (turn-off-extension! "no-such-extension"))
  (unload-all-extensions!))

(test-case "the slow-extension handler is set once, by the loader: a second setter is refused"
  (check-exn #rx"already set" (lambda () (set-slow-extension-handler! void))))
