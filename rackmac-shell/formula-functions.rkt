#lang racket/base
;; Functions that a part adds for the formulas under a note's tables and for views:
;;
;;   (register! 'formula-function 'net (lambda (gross) (/ gross 1.25)))
;;
;; They are the only code of a part that a note's text can call, by the name alone.
(require racket/list "../rackmac-kernel/main.rkt")
(provide formula-function-kind formula-functions function-named)

(define-registry-kind formula-function
  #:key symbol? #:value procedure? #:access '(documents read)
  #:doc "A function for the formulas under a note's tables and for views: it is given numbers, texts and booleans, and gives one of them.")
(define (formula-functions) (registry-entries 'formula-function))
(define ((function-named entries) name)
  (define e (findf (lambda (e) (string-ci=? (symbol->string (entry-key e)) name)) entries))
  (and e (entry-value e)))
