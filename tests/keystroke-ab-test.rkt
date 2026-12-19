#lang racket/base
;; tools/keystroke-ab.rkt's arithmetic (the processes it runs are measured, not tested): the A/A spread,
;; its 2% floor, and the verdict. No GUI.
(require rackunit "../tools/keystroke-ab.rkt")

(test-case "median is the middle of the sorted figures"
  (check-equal? (median '(5 1 3)) 3)
  (check-equal? (median '(4.0 4.2 9.0 4.1 4.3)) 4.2))

(test-case "the spread is A against A again, with a floor of 2% of A"
  (define-values (ma mb ma2 spread raw) (summarize '(10 10 10) '(10.5 10.5 10.5) '(10.4 10.4 10.4)))
  (check-equal? (list ma mb ma2) '(10.4 10.5 10.4) "A is A and A' pooled (the median of six)")
  (check-= raw 0.4 1e-9)
  (check-= spread 0.4 1e-9 "the A/A difference when it is above the floor")
  (define-values (_a _b _c spread2 raw2) (summarize '(10 10 10) '(10 10 10) '(10.01 10.01 10.01)))
  (check-= spread2 0.2002 1e-9 "the floor, 2% of the pooled baseline")
  (let-values ([(_a _b _c s _r) (summarize '(10 10 10) '(10 10 10) '(10.01 10.01 10.01) #:floor 0.05)])
    (check-= s 0.5005 1e-9 "launch's floor is 5%"))
  (check-= raw2 0.01 1e-9))

(test-case "B is no slower than A beyond the spread, or it is not"
  (check-eq? (verdict-for 10.0 10.3 0.4) 'ok)
  (check-eq? (verdict-for 10.0 10.5 0.5) 'ok "exactly the spread")
  (check-eq? (verdict-for 10.0 10.75 0.5) 'slower)
  (check-eq? (verdict-for 10.0 8.0 0.4) 'ok "faster is no slower"))
