#lang rackmac/part
;; What Markdown's commands share: the note they run in, the edits they make, and a command with its menu line.
(require racket/list rackmac/documents rackmac/editor rackmac/shell rackmac/text)
(provide here in-note? in-note-to-change? caret selected view-now edit-note!
         add-command! add-format-command!)

(define here (in-kind 'markdown))

(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown)))

(define (in-note-to-change? ctx)
  (and (in-note? ctx) (not (read-only-document? (context-record ctx)))))

(define (view-now ctx)
  (and (context-view ctx) (view-of (signal-peek workspace-signal) (context-view ctx))))

(define (selected ctx)
  (define its (view-now ctx))
  (define range (and its (view-state-selection its)))
  (if range
      (values (sel-range-from (selection-main range)) (sel-range-to (selection-main range)))
      (values 0 0)))

(define (caret ctx)
  (define-values (from _to) (selected ctx))
  from)

;; Makes the edits in the command's document. base: the version they were made for.
(define (edit-note! ctx edits #:label label #:base [base #f] #:typing? [typing? #f])
  (define record (or (context-record ctx) (error "There is no note here.")))
  (when (read-only-document? record) (error "This document can be read here, and not changed."))
  (define number (context-document ctx))
  (define now (document-record-version record))
  (define version (or base now))
  (define s (call-service 'documents 'read number))
  (define then
    (cond [(= version (snapshot-version s)) (snapshot-value s)]
          [(call-service 'documents 'since number version) => (lambda (missed) (and (pair? missed) (commit-before (first missed))))]
          [else #f]))
  (unless then (error (format "~a: the document has moved on" label)))
  (define note (if typing?
                   (hasheq 'label label 'typing? #t 'new-step? (not (document-modified? record)))
                   (hasheq 'label label)))
  (unless (call-service 'documents 'commit-one number version (text-change then edits) note)
    (error "That part of the document cannot be changed here.")))

(define (add-command! name title help run #:applies [applies in-note?] #:scope [scope here]
                      #:arguments [arguments '()] #:repeatable? [repeatable? #t])
  (register! 'command name
             (make-command name run #:title title #:help help #:applies applies
                           #:arguments arguments #:repeatable? repeatable?)
             #:scope scope #:doc help))

(define (add-format-command! name title help run group order keys)
  (add-command! name title help run)
  (register! 'menu-item name (menu-item name 'format group order) #:scope here)
  (when keys (register! 'key-binding (key-chord keys) (invocation-template name '()) #:scope here)))
