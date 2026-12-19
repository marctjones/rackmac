#lang racket/base
;; THROWAWAY (GATE part 2, step 1): rule 4's success path. Its main.rkt does not import api.rkt, so a dependent's
;; require of api.rkt is answered by share-from-extension!'s dynamic-require in this extension's namespace.
(require "../../command.rkt")
(module load-order racket/base (provide priority) (define priority 10))
(define-command (rule4-a-probe) #:menu #f (void))
