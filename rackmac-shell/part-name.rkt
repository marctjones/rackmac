#lang racket/base
;; What a part is called where people read it: by its id, but for those of Rackmac's own whose name in words is written differently.
(require racket/contract/base)
(provide (contract-out [part-name (-> symbol? string?)]))

(define in-words (hasheq 'wordprocessor "Word Processor"))
(define (part-name id) (hash-ref in-words id (lambda () (symbol->string id))))
