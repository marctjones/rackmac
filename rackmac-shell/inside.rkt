#lang racket/base
;; While something that stands in a text has the keyboard, such as a table of a note, the commands act on the place in the text that it says, and the text
;; view around it keeps its own caret and does not scroll there. All of it is for the window's thread.
(require racket/contract/base "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide (contract-out
          [inside? (-> view-id? boolean?)]
          [select-inside! (-> view-id? any/c void?)]       ; the selection, in the places of the view's text
          [back-outside! (-> view-id? any/c void?)]))      ; the text view has the keyboard again, with this selection of its own

(define views (make-hasheqv))
(define (inside? view) (hash-has-key? views view))
(define (select-inside! view selection)
  (hash-set! views view #t)
  (void (update-view! view #:selection selection)))
(define (back-outside! view selection)
  (when (inside? view)
    (hash-remove! views view)
    (void (update-view! view #:selection selection))))
