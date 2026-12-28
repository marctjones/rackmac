#lang rackmac/part
;; What the commands of a note change it with.
(require racket/list rackmac/documents rackmac/markdown rackmac/shell rackmac/text)
(provide here in-note? in-writable-note?
         selected                ; a context -> from and to, the same twice where only the caret is
         tree-in text-in         ; a context -> the note as a tree, as a rope
         whole-text              ; a context -> the note as a string
         words-between           ; a context, from, to -> string
         change!                 ; a context, the edits, each a (list from to words) or an md:edit, #:label for Undo -> void. Raises when the text cannot be changed
         select!)                ; a context, from, to; #:jump?: whether Go Back leads to where the caret was

(define here (in-kind 'markdown))
(define (in-note? ctx) (and (context-view ctx) (context-document ctx) #t))
(define (in-writable-note? ctx) (and (in-note? ctx) (not (read-only-here? ctx))))
(define (selected ctx) (apply values (or (context-selection ctx) '(0 0))))
(define (tree-in ctx) (parsed (context-value ctx)))
(define (text-in ctx) (document-text (context-value ctx)))
(define (whole-text ctx) (rope->string (text-in ctx)))
(define (words-between ctx from to) (rope-ref-string (text-in ctx) from to))

(define (change! ctx edits #:label label) (unless (null? edits) (commit! ctx (map as-list edits) label)))
(define (as-list e) (if (md:edit? e) (list (md:edit-start e) (md:edit-end e) (md:edit-text e)) e))
(define (commit! ctx edits label)
  (define number (context-document ctx))
  (define now (call-service 'documents 'read number))
  (unless (same-value? (snapshot-value now) (context-value ctx)) (error (format "~a: the document has moved on" label)))       ; the edits are of the text that the command was run in
  (unless (call-service 'documents 'commit-one number (snapshot-version now) (text-change (snapshot-value now) edits) (hasheq 'label label))
    (error "That part of the document cannot be changed here."))
  (void))
(define (select! ctx from [to from] #:jump? [jump? #f]) (void (run-named-command 'select-range ctx from to jump?)))
