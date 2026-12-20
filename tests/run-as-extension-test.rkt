#lang racket/base
;; Hardening item 10, "run this as that extension" (docs/PLAN-2026-12-20-BETTER-EMACS.md, stage A2): what an
;; extension's command or wrap registers or starts when it runs, after the extension has loaded, is the
;; extension's, so its unload takes it away. call-as-extension does the same for a timer's or a callback's work.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit
         "../rackmac/command.rkt" "../rackmac/hook.rkt"
         (only-in "../rackmac/owner.rkt" make-extension current-extension unload-extension! call-as-extension
                  extension-custodian set-extension-custodian!))

;; An extension record with a custodian of its own, as eval.rkt makes one.
(define (extension! name)
  (define e (make-extension name))
  (set-extension-custodian! e (make-custodian))
  e)

(define heard '())
(define (hear! v) (set! heard (cons v heard)))

(test-case "a command's body registers as its extension, even when the core runs it"
  (define e (extension! "ra-commands"))
  (parameterize ([current-extension e])
    (register-command! 'ra-add-hook (lambda () (add-hook! 'ra-probe hear!))))
  (check-false (current-extension) "the core runs it, with no extension of its own")
  (run-command 'ra-add-hook)
  (set! heard '())
  (run-hook 'ra-probe 1)
  (check-equal? heard '(1) "the hook it added runs")
  (unload-extension! e)
  (set! heard '())
  (run-hook 'ra-probe 2)
  (check-equal? heard '() "and leaves with the extension")
  (check-false (find-command 'ra-add-hook)))

(test-case "a thread a command starts belongs to its extension and stops at the unload"
  (define e (extension! "ra-threads"))
  (define started #f)
  (parameterize ([current-extension e])
    (register-command! 'ra-start-thread (lambda () (set! started (thread (lambda () (sync never-evt)))))))
  (run-command 'ra-start-thread)
  (check-false (thread-dead? started))
  (unload-extension! e)
  (sync/timeout 1 (thread-dead-evt started))
  (check-true (thread-dead? started) "the extension's custodian took it"))

(test-case "a wrap runs as the extension that added it, not the command's"
  (define owner (extension! "ra-owner"))
  (define wrapper (extension! "ra-wrapper"))
  (define seen '())
  (parameterize ([current-extension owner])
    (register-command! 'ra-wrapped (lambda () (set! seen (cons (cons 'body (current-extension)) seen)))))
  (parameterize ([current-extension wrapper])
    (wrap-command!* 'ra-wrapped (lambda (next) (set! seen (cons (cons 'wrap (current-extension)) seen)) (next))))
  (run-command 'ra-wrapped)
  (check-eq? (cdr (assq 'wrap seen)) wrapper)
  (check-eq? (cdr (assq 'body seen)) owner)
  (unload-extension! wrapper)
  (unload-extension! owner))

(test-case "call-as-extension: a callback's work is the extension's; an unloaded one's code does not run"
  (define e (extension! "ra-callback"))
  (call-as-extension e (lambda () (add-hook! 'ra-later hear!)))
  (set! heard '())
  (run-hook 'ra-later 'x)
  (check-equal? heard '(x))
  (check-eq? (call-as-extension e current-custodian) (extension-custodian e))
  (unload-extension! e)
  (set! heard '())
  (run-hook 'ra-later 'y)
  (check-equal? heard '() "its hook left with it")
  (check-exn #rx"was unloaded" (lambda () (call-as-extension e void)))
  (check-equal? (call-as-extension #f (lambda () 'core)) 'core "#f is the core's work, run as it is"))
