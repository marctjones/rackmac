#lang racket/base
;; Rackmac in a real window, on GitHub's machines only (rackmac #970, #971, #972). Each scene (scenes.rkt) is a run of Rackmac, a process of its own,
;; for a person whose folder is new or who was there before.
(require "only-on-github.rkt" rackunit compiler/find-exe racket/file racket/runtime-path)

(define-runtime-path rackmac.rkt "rackmac.rkt")
(define (new-person) (make-temporary-directory "person-~a"))

;; Runs the scene, and gives what it ended with; #f when it did not end in five minutes, and was killed.
(define (play person scene #:files [files '()])
  (define variables (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! variables #"RACKMAC_TEST_PERSON" (path->bytes person))
  (define-values (run out in _errors)
    (parameterize ([current-environment-variables variables] [current-subprocess-custodian-mode 'kill])
      (apply subprocess (current-output-port) #f (current-error-port) (find-exe) rackmac.rkt (symbol->string scene) files)))
  (close-output-port in)
  (define ended? (sync/timeout 300 run))
  (unless ended? (subprocess-kill run #t))
  (and ended? (subprocess-status run)))

(test-case "Rackmac starts with its start screen, and shows a document of each format"
  (check-equal? (play (new-person) 'show) 0))
