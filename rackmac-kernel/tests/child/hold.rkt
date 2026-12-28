#lang racket/base
;; Has a file open for so many seconds, as a program does that looks for viruses or makes a backup. For whole-file-test.rkt.
(define-values (path seconds) (apply values (vector->list (current-command-line-arguments))))
(call-with-input-file path
  (lambda (in)
    (displayln "ready")
    (flush-output)
    (sleep (string->number seconds))))
