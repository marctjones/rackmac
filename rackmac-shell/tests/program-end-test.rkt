#lang racket/base
;; When the custodian that a part's program belongs to is shut down, the program ends, and what it started too (host.rkt): with a limit on its memory and without.
;; Started as rackmac-kernel/private/doors.rkt does it. A file that a program writes to again and again shows by its size whether it still runs.
(require "isolated.rkt" rackunit compiler/find-exe racket/file "../../rackmac-kernel/main.rkt" (only-in "../host.rkt"))

(define folder (make-temporary-directory))
(define limited-program (entry-value (registry-lookup 'host-door 'limited-program)))
(define racket (find-exe))
(define (racket-with expression) (list "-l" "racket/base" "-e" (format "~s" expression)))
(define (writes-for-ever file) `(let loop () (with-output-to-file ,(path->string file) #:exists 'append (lambda () (write-string "x"))) (sleep 0.1) (loop)))
(define (soon? there?) (let loop ([left 600]) (or (there?) (and (positive? left) (begin (sleep 0.05) (loop (sub1 left)))))))
(define (goes-on? file) (define before (file-size file)) (sleep 1.5) (> (file-size file) before))

(define (ends-with-all? megabytes)
  (define-values (its childs) (values (make-temporary-file #:base-dir folder) (make-temporary-file #:base-dir folder)))
  (define expression
    `(begin (define-values (p out in err) (subprocess (current-output-port) #f (current-error-port) ,(path->string racket) ,@(racket-with (writes-for-ever childs))))
            ,(writes-for-ever its)))
  (define callers (make-custodian))
  (define-values (process _out _in _errors _limited?)
    (parameterize ([current-custodian callers] [current-subprocess-custodian-mode 'kill] [subprocess-group-enabled #t])
      (limited-program racket (racket-with expression) megabytes)))
  (define both? (soon? (lambda () (and (positive? (file-size its)) (positive? (file-size childs))))))
  (custodian-shutdown-all callers)
  (check-true both?)
  (check-not-false (sync/timeout 30 process))
  (sleep 1)
  (not (or (goes-on? its) (goes-on? childs))))

(test-case "a program ends with its custodian, and so does what it started"
  (check-true (ends-with-all? #f)))
(when (eq? (system-type) 'windows)      ; elsewhere the limit counts addresses, which Racket needs many of
  (test-case "so does one with a limit on its memory"
    (check-true (ends-with-all? 2000))))
(delete-directory/files folder)
