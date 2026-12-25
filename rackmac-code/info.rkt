#lang info
;; What the words of a program are, for colouring it. No Rally, and nothing of Rackmac.
(define collection "rackmac-code")
(define deps '("base" "syntax-color-lib"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Splits the text of a program into comments, strings, names and numbers, for colouring it")
(define pkg-authors '("marctjones"))
(define license 'MIT)
