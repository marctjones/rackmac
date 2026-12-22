#lang racket/base
;; The tree of a Markdown note's value. A text is parsed once: the look asks for it in the background, and a command soon after
;; finds it there. A command on a text that has just changed parses it itself.
(require racket/contract/base "../../rackmac-kernel/main.rkt" (prefix-in md: "../../rackmac-markdown/main.rkt"))
(provide (contract-out [parsed (-> text-value? md:document?)]))

(define trees (make-weak-hasheq))   ; a text -> its tree, while something else keeps the text
(define (parsed value)
  (define text (text-value-text value))
  (or (hash-ref trees text #f)
      (let ([tree (md:parse-document (text-value-string value) #:extensions md:all-extensions)])
        (hash-set! trees text tree)
        tree)))
