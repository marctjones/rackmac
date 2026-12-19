#lang racket/base
;; THROWAWAY (GATE part 2, step 1): the door rule4-b uses. Its instance is rule4-a's.
(require "../../command.rkt")
(provide rule4-a-token)
(define rule4-a-token (gensym 'rule4-a))
(define-command (rule4-a-api-probe) #:menu #f (void))
