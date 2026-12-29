#lang racket/base
;; What a program with a model can ask of Rackmac beside reading its windows (docs/CLAUDE-CODE.md), as Rally's door has it (rally/door-tools). It loads no window, so claude-code.rkt, which
;; does what they say, and mcp.rkt, which tells of them before Rackmac runs, have the same.
(require racket/contract/base (only-in "../rally/rally/door-tools.rkt" door-tool door-tool?) "assistant-tool-list.rkt")
(provide (contract-out [as-door-tool (-> listed? door-tool?)] [claude-code-tools (listof door-tool?)]))

;; What more than reading the documents needs, such as the code of parts, is only for a program that may offer parts too. Only an offer asks the person something.
(define (as-door-tool t)
  (door-tool (listed-name t) (if (listed-asks? t) 'ask 'read) #:needs (if (eq? (listed-needs t) 'read) 'read 'ask) #:description (listed-help t) #:inputs (listed-schema t)))
(define claude-code-tools (map as-door-tool claude-code-list))
