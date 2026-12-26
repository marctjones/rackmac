#lang racket/base
;; What the window's libraries give a part (rackmac #946): elements and views, which only a program with a window offers. They must
;; lead to no file either. The rest of what a part may reach is tested in rackmac-kernel/tests.
(require "isolated.rkt" rackunit "../../rackmac-kernel/main.rkt" "support.rkt")
(start-shell!)

;; Loads a part with this library, calls it, and ends it.
(define serial 0)
(define (as-part library needs body)
  (set! serial (add1 serial))
  (define p
    (load-approved! (part-folder (string->symbol (format "reach-~a" serial)) `((needs ,@needs))
                                 `(require ,library) '(provide start) `(define (start grants) (lambda () ,body)))))
  (dynamic-wind void (lambda () ((part-started p))) (lambda () (end-part! p))))
(define-syntax-rule (refused rx body ...) (check-exn rx (lambda () body ...)))
(define elements '((view elements)))
(define a-file (path->string (put! "picture.png" "not a picture")))

(test-case "a part has the window's elements only when it was given them"
  (refused #rx"when it was given what the library needs" (as-part 'rackmac/elements '() 1))
  (check-equal? (as-part 'rackmac/elements elements 1) 1))

(test-case "a part's picture is made of bytes, never of a file's name"
  (refused #rx"bytes\\?" (as-part 'rackmac/elements elements `(begin (read-picture ,a-file) 1))))

(test-case "a part drags no file out of the window, and is given none that is dropped"
  (refused #rx"may not drag files out" (as-part 'rackmac/elements elements `(begin (drag-data #:files (list ,a-file)) 1)))
  (refused #rx"is not given dropped files" (as-part 'rackmac/elements elements '(begin (request-drag-data #f '(files) void) 1)))
  (refused #rx"may not drag files out" (as-part 'rackmac/views '() `(begin (drag-description #:files (list ,a-file)) 1))))
