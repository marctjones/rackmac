#lang racket/base
;; A process for whole-file-test.rkt: writes so many bytes into a file with write-whole-file!, and ends with 0 when it was written
;; and with 3 when it raised.
(module+ main
  (require racket/cmdline "../../files.rkt")
  (define-values (path size) (command-line #:args (path size) (values path (string->number size))))
  (exit (with-handlers ([exn:fail? (lambda (_) 3)])
          (write-whole-file! path (make-bytes size (char->integer #\n)))
          0)))
