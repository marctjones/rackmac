#lang racket/base
;; new-buffer! with a mode nobody registered: under RACKMAC_TEST it raises, naming the mode, so a test cannot pass on a
;; plain-text tab by accident; without RACKMAC_TEST the app's silent text-mode fallback stays.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class "../rackmac/editor.rkt")

(define (without-test-env thunk)
  (define old (getenv "RACKMAC_TEST"))
  (environment-variables-set! (current-environment-variables) #"RACKMAC_TEST" #f)
  (dynamic-wind void thunk (lambda () (when old (putenv "RACKMAC_TEST" old)))))

(test-case "under RACKMAC_TEST an unregistered mode raises and names it"
  (check-true (and (getenv "RACKMAC_TEST") #t))
  (check-exn #rx"unknown mode no-such-language-mode" (lambda () (new-buffer! "x" #:mode 'no-such-language-mode)))
  (check-not-false (new-buffer! "y" #:mode 'text-mode) "the plain-text root is always known"))

(test-case "without RACKMAC_TEST the tab falls back to plain text, as the app does"
  (without-test-env
   (lambda ()
     (check-false (getenv "RACKMAC_TEST"))
     (define b (new-buffer! "z" #:mode 'no-such-language-mode))
     (check-true (is-a? b object%))
     (check-eq? (send b get-mode) 'text-mode))))
