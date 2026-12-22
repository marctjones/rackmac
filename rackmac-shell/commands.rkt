#lang racket/base
;; The commands every text document has: an edit from its view, Undo and Redo.
(require racket/contract/base racket/list (only-in "../rally/editor.rkt" changes-between changes-replacements selection-cursor)
         "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide edit-text undo redo text-edits-type)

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
;; The step, and the caret of the view it was asked in, put where the text changed.
(define (step-in-view step ctx)
  (define w (context-workspace ctx))
  (define tx (step w (context-document ctx)))
  (define place (changed-place tx (document-record-value (context-record ctx))))
  (define view (and place (context-view ctx)))
  (if view
      (list tx (make-transaction 'workspace (view-change view (with-view (view-of w view) #:selection (selection-cursor place)))
                                 #:base (workspace-version w) #:undoable? #f))
      tx))
;; The end of what the transaction puts in the text, or #f when it changes no text.
(define (changed-place tx value)
  (define-values (new _inverse) (change-apply (transaction-change tx) value))
  (define edits
    (if (and (text-value? value) (text-value? new))
        (changes-replacements (changes-between (text-value-text value) (text-value-text new)))
        '()))
  (and (pair? edits)
       (for/fold ([place 0] [shift 0] #:result place) ([e (in-list edits)])
         (define end (+ (first e) shift (string-length (third e))))
         (values end (- end (second e))))))

(define-command (undo)
  #:title "Undo" #:help "Takes back the last change to this document." #:applies (has undo-transaction)
  (step-in-view undo-transaction ctx))
(define-command (redo)
  #:title "Redo" #:help "Makes the change again that Undo took back." #:applies (has redo-transaction)
  (step-in-view redo-transaction ctx))
