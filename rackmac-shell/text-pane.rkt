#lang racket/base
;; A text document in a pane: Rally's text view over the kernel's value. The view holds no text of its own. What a person
;; types is an edit-text command; the view then shows the document the kernel has, whoever changed it.
(require racket/contract/base
         (only-in "../rally/main.rkt" default-text-keymap signal-map signal-peek)
         (only-in "../rally/editor.rkt" changes-replacements make-editor-state text-view text-view? transaction-changes)
         "../rackmac-kernel/main.rkt" (only-in "commands.rkt") "workspace.rkt")   ; commands.rkt registers edit-text
(provide (contract-out [text-pane (-> view-id? text-view?)]))

;; Undo is the kernel's, for every kind of document: without a command of that name in its keys the view leaves it to the menu.
(define keymap
  (for/hash ([(key command) (in-hash (default-text-keymap))] #:unless (memq command '(undo redo))) (values key command)))

(define nothing (make-text-value ""))
(define (text-pane view)
  ;; Closed, a view is out of the workspace before its element is out of the window.
  (define (value-in w)
    (define record (view-record w view))
    (if record (document-record-value record) nothing))
  (define value (signal-map value-in workspace-signal #:equal? eq?))
  (text-view (signal-map (lambda (v) (make-editor-state (text-value-text v) #:properties (text-value-properties v))) value #:equal? eq?)
             #:grow 1 #:name "Document" #:keymap keymap
             #:on-change (lambda (_state edit)
                           (define version (document-record-version (view-record (signal-peek workspace-signal) view)))
                           (run! view 'edit-text #:source 'key (changes-replacements (transaction-changes edit)) version))))
