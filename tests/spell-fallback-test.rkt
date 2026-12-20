#lang racket/base
;; Spelling on Windows and Linux: the extension loads, its launch function runs, there is no checker, and macOS's
;; spell-mac.rkt is never loaded (spell.rkt lazy-requires it on macOS only, so AppKit stays off other platforms).
;; The platform is forced through current-platform, the core parameter spell.rkt asks. Loader only (rule 6): what the
;; test reads comes from the loaded instance (extension-ref). On a Mac, the macOS case shows the probe is not vacuous.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit
         (only-in "../rackmac/platform.rkt" current-platform)
         (only-in "../rackmac/eval.rkt" load-builtin-extensions! extension-ref)
         (only-in "../rackmac/owner.rkt" unload-extension!)
         (only-in "../rackmac/hook.rkt" failed-launch-handlers)
         (only-in (submod "../rackmac/hook.rkt" for-tests) run-launch-handlers-of)
         (only-in "../rackmac/smoke-registry.rkt" run-registered-smoke-checks))

(define (spelling-failures)
  (filter (lambda (f) (equal? (car f) "spelling")) (failed-launch-handlers)))
(define (spelling-smoke)
  (assoc "spelling" (run-registered-smoke-checks)))

(define (with-spelling platform proc)
  (parameterize ([current-platform platform])
    (define loaded (load-builtin-extensions! #:only '("spelling")))
    (check-equal? (length loaded) 1 (format "~a: Spelling loads" platform))
    (define (ref name) (extension-ref (car loaded) name))
    (dynamic-wind void
                  (lambda () (proc ref))
                  (lambda () (for-each unload-extension! (reverse loaded))))))

(for ([platform '(linux windows)])
  (test-case (format "~a: Spelling loads and falls back to no checker, and spell-mac.rkt is never loaded" platform)
    (with-spelling platform
      (lambda (ref)
        (check-false ((ref 'spell-mac-loaded?)) "loading Spelling does not load spell-mac.rkt")
        (define failures-before (length (spelling-failures)))
        (run-launch-handlers-of "spelling" 'launch-enable)
        (check-equal? (length (spelling-failures)) failures-before "its launch-enable function raised nothing")
        (check-eq? ((ref 'current-spell-checker)) (ref 'null-spell-checker) "no checker")
        (check-equal? (spelling-smoke) (list "spelling" #t "no checker: no word is marked") "the smoke line says so")
        (check-false ((ref 'spell-mac-loaded?)) "nor did launch-enable or the smoke check")))))

(when (eq? (system-type 'os) 'macosx)
  (test-case "macOS: launch-enable loads spell-mac.rkt and makes the system checker current (the probe above is live)"
    (with-spelling 'mac
      (lambda (ref)
        (check-false ((ref 'spell-mac-loaded?)) "not at load: only on first use")
        (run-launch-handlers-of "spelling" 'launch-enable)
        (check-true ((ref 'spell-mac-loaded?)) "launch-enable loads it")
        (check-not-eq? ((ref 'current-spell-checker)) (ref 'null-spell-checker) "the system checker is current")))))
