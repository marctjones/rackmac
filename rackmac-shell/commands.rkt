#lang racket/base
;; What every command that edits a text does it with, and the one that a text view sends as a person types. Undo and Redo are the
;; history part's.
(require racket/contract/base racket/list
         "../rackmac-kernel/main.rkt" "../rackmac-kernel/part/documents.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" text-change [document? text?]))
(provide edit-text replace-text text-edits-type
         (contract-out [read-only-document? (-> document-record? boolean?)]   ; whether its kind can only be shown
                       [edit-document! (->* (context? edits/c #:label string?) (#:base exact-nonnegative-integer? #:typing? boolean?) void?)]))

(define (read-only-document? record)
  (define kind (registry-lookup 'document-kind (document-record-kind record)))
  (and kind (document-kind-read-only? (entry-value kind))))

(define edits/c (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))

;; Makes the edits in the command's document. base: the version of the document they were made for; the documents service moves
;; them past what was changed since. Typing in a document with nothing to save begins a step, so that Undo can stop at what was saved:
;; a save is no commit, and the history knows only those.
(define (edit-document! ctx edits #:label label #:base [base (document-record-version (context-record ctx))] #:typing? [typing? #f])
  (define number (context-document ctx))
  (define record (context-record ctx))
  (when (read-only-document? record) (raise-user-error "This document can be read here, and not changed."))
  (define then
    (cond [(= base (document-record-version record)) (document-record-value record)]
          [(call-service 'documents 'since number base) => (lambda (missed) (and (pair? missed) (commit-before (first missed))))]
          [else #f]))
  (unless (and then
               (call-service 'documents 'commit-one number base (text-change then edits)
                             (if typing?
                                 (hasheq 'label label 'typing? #t 'new-step? (not (document-modified? record)))
                                 (hasheq 'label label))))
    (raise-user-error (if (= base (document-record-version record))
                          "That part of the document cannot be changed here."      ; a change-filter refused it
                          (format "~a: the document has moved on" label)))))

;; Not a value a person picks, so it has no parent among the types of things that can be shown.
(define-presentation-type text-edits
  #:contract edits/c
  #:noun "changes to a text" #:parent #f #:examples (list '((0 0 "a")))
  #:doc "Replacements in a text: from, to and what goes there, all in the text as it was.")

;; version: of the document the edits were made for.
(define-command (edit-text [edits text-edits-type] [version number-type #:optional])
  #:title "Type" #:help "Changes the text as it was typed, pasted or deleted."
  #:applies (lambda (ctx) (text? (context-value ctx)))
  (edit-document! ctx edits #:base (or version (document-record-version (context-record ctx))) #:label "Typing" #:typing? #t))

;; The same for what is replaced by a search, however many places: one step of undo, which no typing joins.
(define-command (replace-text [edits text-edits-type] [version number-type #:optional])
  #:title "Replace" #:help "Puts other text in the places that were found."
  #:applies (lambda (ctx) (text? (context-value ctx)))
  (edit-document! ctx edits #:base (or version (document-record-version (context-record ctx))) #:label "Replace"))
