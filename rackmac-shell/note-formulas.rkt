#lang racket/base
;; The formulas under the tables of a note (rackmac-notes/table-formulas.rkt), worked out with the functions that parts have added. For rackmac/markdown.
(require racket/contract/base
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-kernel/part/text.rkt" document-text document? rope->string)
         "../rackmac-notes/table-formulas.rkt" (only-in "date-words.rkt" today) "formula-functions.rkt" "markdown-parse.rkt")
(provide formula-block?
         (contract-out
          [rename table-above table-of-formulas (-> list? any/c any/c)]          ; the blocks of a note and one with formulas: the table that they are for, or #f
          [has-formula? (-> document? boolean?)]                                 ; quick, without the tree
          ;; The edits that make the cells what their formulas come to, and what is wrong. call-functions?: whether those of parts are called; the cells of those that are not stay as they are.
          [note-formulas (->* (document?) (any/c) (values list? list?))]
          [rename problem-from formula-problem-from (-> problem? exact-nonnegative-integer?)]
          [rename problem-to formula-problem-to (-> problem? exact-nonnegative-integer?)]
          [rename problem-words formula-problem-words (-> problem? string?)]))

(define (has-formula? value) (regexp-match? #px"(?m:^ {0,3}(?:`{3,}|~{3,})\\s*(?i:formula))" (rope->string (document-text value))))
;; The functions are other parts', which whoever asks for this may not see.
(define note-formulas
  (kernels-own
   (lambda (value [call-functions? #t])
     (define named (function-named (formula-functions)))
     (formula-results (parsed value) #:today (today) #:function (if call-functions? named (lambda (name) (and (named name) 'later)))))))
