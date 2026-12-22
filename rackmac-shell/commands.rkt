#lang racket/base
;; The commands every text document has: an edit from its view, Undo and Redo.
(require racket/contract/base "../rackmac-kernel/main.rkt")
(provide edit-text undo redo)

;; Not a value a person picks, so it has no parent among the types of things that can be shown.
(define-presentation-type text-edits
  #:contract (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))
  #:noun "changes to a text" #:parent #f #:examples (list '((0 0 "a")))
  #:doc "Replacements in a text: from, to and what goes there, all in the text as it was.")

;; version: of the document the edits were made for. The kernel moves them past what was committed since.
(define-command (edit-text [edits text-edits-type] [version number-type #:optional])
  #:title "Type" #:help "Changes the text as it was typed, pasted or deleted."
  #:applies (lambda (ctx) (text-value? (context-value ctx)))
  (make-transaction (context-document ctx) (text-change edits)
                    #:base (or version (document-record-version (context-record ctx))) #:label "Typing"))

(define ((has step) ctx) (and (context-document ctx) (step (context-workspace ctx) (context-document ctx)) #t))
(define-command (undo)
  #:title "Undo" #:help "Takes back the last change to this document." #:applies (has undo-transaction)
  (undo-transaction (context-workspace ctx) (context-document ctx)))
(define-command (redo)
  #:title "Redo" #:help "Makes the change again that Undo took back." #:applies (has redo-transaction)
  (redo-transaction (context-workspace ctx) (context-document ctx)))
