#lang rackmac/part
;; What the commands for a note share.
(require racket/list rackmac/documents rackmac/markdown rackmac/shell rackmac/text)
(provide here in-note? in-writable-note? selected tree-in text-in change! select! plain-edit)

(define here (in-kind 'markdown))
(define (in-note? ctx) (and (context-view ctx) (document? (context-value ctx)) #t))
(define (in-writable-note? ctx) (and (in-note? ctx) (can-be-changed? ctx)))
(define (selected ctx) (apply values (or (context-selection ctx) '(0 0))))
(define (tree-in ctx) (parsed (context-value ctx)))
(define (text-in ctx) (rope->string (document-text (context-value ctx))))
(define (plain-edit e) (if (list? e) e (list (md:edit-start e) (md:edit-end e) (md:edit-text e))))
(define (change! ctx edits #:label label)
  (unless (null? edits)
    (define now (call-service 'documents 'read (context-document ctx)))
    (unless (call-service 'documents 'commit-one (context-document ctx) (snapshot-version now) (text-change (snapshot-value now) (map plain-edit edits)) (hasheq 'label label))
      (error "The note cannot be changed here."))))
(define (select! ctx from to) (run-named-command 'select-range ctx from to))
