#lang racket/base
;; How often Rackmac is aborted while it quits (rally #664): plays the scene that quits, again and again, for so many minutes, and says how each ended.
;;   racket quit-often.rkt MINUTES SCENE
(require "only-on-github.rkt" compiler/find-exe racket/file racket/runtime-path)
(define-runtime-path rackmac.rkt "rackmac.rkt")
(define minutes (string->number (vector-ref (current-command-line-arguments) 0)))
(define (now) (current-inexact-monotonic-milliseconds))
(define end (+ (now) (* minutes 60000)))
(define (play person)
  (define variables (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! variables #"RACKMAC_TEST_PERSON" (path->bytes person))
  (define-values (run _out in _errors)
    (parameterize ([current-environment-variables variables] [current-subprocess-custodian-mode 'kill])
      (subprocess (current-output-port) #f (current-error-port) (find-exe) rackmac.rkt (vector-ref (current-command-line-arguments) 1))))
  (close-output-port in)
  (cond [(sync/timeout 90 run) (subprocess-status run)] [else (subprocess-kill run #t) (sync run) 'stuck]))
(define ends
  (let loop ([ends (hash)] [n 1])
    (cond
      [(> (now) end) ends]
      [else
       (define from (now))
       ;; a new person each time: the scene writes its notes again, which one who comes back has open
       (define person (make-temporary-directory "person-~a"))
       (define its (play person))
       (delete-directory/files person #:must-exist? #f)
       (printf "~a: ~a after ~a s\n" n its (/ (round (/ (- (now) from) 100)) 10))
       (flush-output)
       ;; 1 is the scene's own failure, and says nothing of how Rackmac quits
       (when (and (= n 2) (= (hash-ref ends 1 0) 1) (eqv? its 1)) (error 'quit-often "the scene itself fails"))
       (loop (hash-update ends its add1 0) (add1 n))])))
(printf "ENDS ~s\n" ends)
