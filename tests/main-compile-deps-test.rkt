#lang racket/base
;; main.rkt's compile-deps submodule names every built-in extension (rackmac/ext/*.rkt), so
;; `raco make main.rkt` compiles them; a new built-in that is not named fails here.
(require rackunit racket/file racket/list racket/path racket/runtime-path)
(define-runtime-path ext-dir "../rackmac/ext")
(define-runtime-path main-file "../main.rkt")

(test-case "every rackmac/ext/*.rkt is named in main.rkt's compile-deps"
  (define src (file->string main-file))
  (define builtins (for/list ([f (in-list (directory-list ext-dir))]
                              #:when (equal? (path-get-extension f) #".rkt"))
                     (path->string f)))
  (check-true (pair? builtins) "there are built-in extensions on disk")
  (for ([f (in-list builtins)])
    (check-true (regexp-match? (regexp (string-append "\"rackmac/ext/" (regexp-quote f) "\"")) src)
                (format "main.rkt's compile-deps does not name rackmac/ext/~a" f))))
