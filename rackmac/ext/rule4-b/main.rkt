#lang racket/base
;; THROWAWAY (GATE part 2, step 1): depends on rule4-a through its api.rkt (rule 4).
(require "../../command.rkt" "../rule4-a/api.rkt")
(provide token)
(define token rule4-a-token)
(define-command (rule4-b-probe) #:menu #f (void))
