#lang racket/base
;; Contracts on rackmac/api's door (idiom review E3, E4, E6). add-hook!: a hook nobody declared, or a function that cannot take the hook's
;; arguments, is the caller's error at the call. Before, either one was a silent no-op or a failure at the first run.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit "../rackmac/api.rkt")

(test-case "a misspelt hook name is refused, naming the hook list"
  (check-exn #rx"add-hook!.*hook-names" (lambda () (add-hook! 'after-sav (lambda (b) (void))))))

(test-case "a function that cannot take the hook's arguments is refused"
  (check-exn #rx"a function of 1 argument, for the hook after-save"
             (lambda () (add-hook! 'after-save (lambda () (void)))))
  (check-exn #rx"a function of 0 arguments, for the hook before-quit"
             (lambda () (add-hook! 'before-quit (lambda (x) (void))))))

(test-case "a right one is accepted, and one with optional or rest arguments too"
  (define f (lambda (b) (void)))
  (define g (lambda args (void)))
  (add-hook! 'after-save f)
  (add-hook! 'before-quit g)
  (remove-hook! 'after-save f)
  (remove-hook! 'before-quit g))

(test-case "a hook an extension declared is known, with its own arity"
  (declare-hook! 'aht-probe '(a b) "a probe hook")
  (check-exn #rx"a function of 2 arguments" (lambda () (add-hook! 'aht-probe (lambda (a) (void)))))
  (define f (lambda (a b) (void)))
  (add-hook! 'aht-probe f)
  (remove-hook! 'aht-probe f))

;; bind-key! and setting-set! are macros that record their call's file and line; the functions under them are
;; contracted too (idiom review E4), so a wrong argument blames the caller instead of failing deep inside.
(test-case "bind-key! and setting-set! check their arguments under the site-recording macro"
  (check-exn #rx"bind-key!.*expected: symbol\\?" (lambda () (bind-key! "Ctrl-F9" "not-a-symbol")))
  (check-exn #rx"bind-key!.*expected: string\\?" (lambda () (bind-key! 'f9 'save)))
  (check-exn #rx"setting-set!.*expected: symbol\\?" (lambda () (setting-set! "font-size" 12))))
