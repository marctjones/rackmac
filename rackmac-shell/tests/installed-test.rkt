#lang racket/base
;; An installed Rackmac keeps its own folder from parts: its compiled files run as Rackmac's own code (docs/TRUST.md, 9.5).
(require "isolated.rkt" rackunit racket/file "../../rackmac-kernel/main.rkt" "../launch.rkt" "../program.rkt")

(define application (build-path test-temp-dir "Rackmac"))
(define (its . names) (apply build-path application names))
(define compiled (its "lib" "plt" "rackmac" "program" "0" "app" "rackmac-shell" "compiled" "window_rkt.zo"))
(define notes (build-path test-temp-dir "Notes" "a.md"))
(for ([file (in-list (list compiled notes))])
  (make-parent-directory* file)
  (display-to-file "" file))
(run-by! (its "bin" "rackmac") '("--racket") application)
(void (start! #:safe? #f))

(test-case "no part is given anything in it, there already or not"
  (for ([file (in-list (list compiled (its "bin" "rackmac") (its "lib" "new.so") application))])
    (check-false (may-be-granted? file) (path->string file))))
(test-case "what is beside it can be given"
  (check-true (may-be-granted? notes)))
