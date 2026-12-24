#lang racket/base
;; The tree of a Markdown note's value. A text is parsed once: the look asks for it in the background, and a command soon after
;; finds it there. A command on a text that has just changed parses it itself.
(require racket/contract/base "../../rackmac-kernel/part/text.rkt" (prefix-in md: "../../rackmac-markdown/main.rkt"))
(provide (contract-out [parsed (-> document? md:document?)]))

(define trees (make-weak-hasheq))   ; a text -> its tree, while something else keeps the text
(define (parsed value)
  (define text (document-text value))
  (or (hash-ref trees text #f)
      (let ([tree (md:parse-document (rope->string text) #:extensions md:all-extensions)])
        (hash-set! trees text tree)
        tree)))
