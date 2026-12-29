#lang racket/base
;; What is said to a language model and what comes back: the data of main.rkt, for a program that has it before it asks anything. It loads nothing that reaches a network.
(require json racket/contract/base "private/data.rkt")
(define key/c (and/c string? #px"^[!-~]+$"))     ; so that it cannot add a line to the request
(define name/c (and/c string? #px"^[a-zA-Z0-9_-]{1,64}$"))
(provide
 (contract-out
  [struct tool-description ([name name/c] [help string?] [schema hash?])]
  [struct tool-call ([id string?] [name string?] [input (or/c #f hash?)])]
  [struct tool-result ([id string?] [text string?] [error? boolean?])]
  [struct said ([text string?])]
  [struct reply ([text string?] [calls (listof tool-call?)] [stop (or/c 'end 'tools 'length 'refused)] [raw jsexpr?])]
  [struct results ([all (non-empty-listof tool-result?)])]
  [struct model ([service (or/c 'anthropic 'openai 'claude-code)] [address string?] [name string?] [key (or/c #f key/c)])]
  [anthropic-address string?]))

(define anthropic-address "https://api.anthropic.com/v1")
