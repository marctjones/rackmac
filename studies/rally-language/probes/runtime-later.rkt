#lang rally
(state n 1)(define (label) (string-append "n" (if (= n 1) "1" n)))
(window "W" (column (text (label)) (button "x" #:action (lambda () (set! n 5)))))
