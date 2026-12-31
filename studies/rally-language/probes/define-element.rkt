#lang rally
(state on #t)
(window "W" (define it (if on (text "a") (text "b"))) (column it))
