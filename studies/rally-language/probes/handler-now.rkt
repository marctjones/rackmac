#lang rally
(state n 1)(define (go!) (set! n 2))
(window "W" (column (button "x" #:action (go!))))
