#lang racket/base
;; While something that stands in a text has the keyboard, such as a table of a note, the commands act on the place in the text that it says, and the text
;; view around it keeps its own caret and does not scroll there. All of it is for the window's thread.
(require racket/contract/base "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide (contract-out
          [inside? (-> view-id? boolean?)]
          [select-inside! (-> view-id? any/c void?)]       ; the selection, in the places of the view's text
          [back-outside! (-> view-id? any/c void?)]        ; the text view has the keyboard again, or Find selected in it: this selection of its own counts
          ;; What stands in the text hears when the text around it gets the keyboard, since the selection may be in it. Gives what ends that.
          [hear-outside! (-> view-id? (-> any) (-> void?))]
          [outside-focused! (-> view-id? void?)]))

(define views (make-hasheqv))
(define (inside? view) (hash-has-key? views view))
(define (select-inside! view selection)
  (hash-set! views view #t)
  (void (update-view! view #:selection selection)))
(define (back-outside! view selection)
  (when (inside? view)
    (hash-remove! views view)
    (void (update-view! view #:selection selection))))

(define hearing (make-hasheqv))   ; view -> the procedures
(define (hear-outside! view proc)
  (hash-update! hearing view (lambda (its) (cons proc its)) '())
  (lambda ()
    (define left (remq proc (hash-ref hearing view '())))
    (if (null? left) (hash-remove! hearing view) (hash-set! hearing view left))))
(define (outside-focused! view) (for ([proc (in-list (hash-ref hearing view '()))]) (proc)))
