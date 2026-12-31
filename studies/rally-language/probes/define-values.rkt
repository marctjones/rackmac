#lang rally
(state n 1)
(window "W" (define-values (a b) (values n 2)) (column (text (format "~a" a)) (button "x" #:action (lambda () (set! n 5)))))
