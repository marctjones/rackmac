#lang racket/base
;; Hardening item 9: each door's names are a checked list (tools/door-names.rkt). A name that leaves a door breaks
;; the extensions that use it, and a name that joins one is a promise; either is made on purpose, by writing the
;; record again in the same commit (`racket tools/door-names.rkt write`).
(require rackunit racket/string "../tools/door-names.rkt")

(test-case "each door provides exactly the names recorded in tools/door-names.rktd"
  (define diffs (compare-doors))
  (check-equal? diffs '()
                (string-join
                 (for/list ([x (in-list diffs)])
                   (format "~a: added ~a; gone ~a" (car x) (cadr x) (caddr x)))
                 "\n"
                 #:before-first "A door's names changed. If on purpose, run `racket tools/door-names.rkt write` and say in the commit what was added or removed (a removed name breaks extensions):\n")))

(test-case "the doors include the core's api and each built-in's api.rkt"
  (check-not-false (member "rackmac/api.rkt" (doors)))
  (check-not-false (member "rackmac/ext/library/api.rkt" (doors)))
  (check-true (pair? (door-names "rackmac/api.rkt"))))
