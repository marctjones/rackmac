#lang racket/base
;; The shipped parts as they are in the package that people install: compiled already (compile-shipped!, #1074). The kernel has a home of this test's own here.
(require "../../rally/rally-tests/temp.rkt" rackunit racket/file "../main.rkt")

(define top (make-temporary-directory "compiled-parts-~a"))
(define (at . steps) (apply build-path top steps))
(define (write-part! folder says)
  (make-directory* folder)
  (display-to-file "(part 1 (id greeter))" (build-path folder "part.rktd") #:exists 'truncate)
  (display-to-file (format "#lang rackmac/part\n(require racket/match rackmac/text \"words.rkt\")\n(provide start)\n(define (start _) (lambda (name) (match name [(? string? n) (string-append ~s (tidy n))])))\n" says)
                   (build-path folder "main.rkt") #:exists 'truncate)
  (display-to-file "#lang rackmac/part\n(provide tidy)\n(define (tidy s) (string-upcase s))\n" (build-path folder "words.rkt") #:exists 'truncate))

(write-part! (at "built" "greeter") "Hello ")
(compile-shipped! (at "built") (list (at "built" "greeter")))
(rename-file-or-directory (at "built") (at "installed"))
(set-kernel-home! #:file (at "kernel.rktd") #:shipped (at "installed") #:kept-in (at "kept"))
(define (greeting)
  (define-values (parts _questions) (load-parts! (list (at "installed" "greeter"))))
  (check-equal? (length parts) 1)
  (begin0 (call-part (car parts) (part-started (car parts)) "ann") (end-part! (car parts))))

(test-case "a part that was compiled for the package is not compiled again, also in another place"
  (check-equal? (greeting) "Hello ANN")
  (check-false (directory-exists? (at "kept"))))
(test-case "one that is not what was compiled is compiled, and kept in the person's folder"
  (write-part! (at "installed" "greeter") "Goodbye ")
  (check-equal? (greeting) "Goodbye ANN")
  (check-equal? (map path->string (directory-list (at "kept"))) '("greeter.zo")))
