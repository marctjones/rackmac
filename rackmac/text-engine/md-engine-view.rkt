#lang racket/base
;; The Formatted / Markdown Source view of a Markdown note in the engine, for md-view.rkt: View > Show
;; Markdown Source, the status segment and the view a note opens in reach the engine through here.
;; The view itself is md-engine-styles.rkt's field (`md-view-transaction`): two decoration sets over
;; the same text, so switching changes no character, adds no undo step and leaves the note unmodified.
;;
;; md-view.rkt is required by modes.rkt, which editor.rkt requires, and text-engine/document.rkt
;; requires editor.rkt: so the engine document is recognised here by its methods (as
;; md-engine-folds.rkt does), not by its class.
(require racket/class
         (only-in "../text-lib.rkt" editor-state-length)
         (only-in "view.rkt" doc-dispatch!)
         (only-in "md-engine-styles.rkt" md-view-transaction state-md-view))
(provide engine-markdown-note engine-markdown-view set-engine-markdown-view! engine-markdown-length)

(define (engine-document? d)
  (and (object? d)
       (object-method-arity-includes? d 'get-state 0)
       (object-method-arity-includes? d 'get-shared-doc 0)))

;; The tab's engine document when it is a Markdown note in the engine (its state has the view's
;; field), else #f.
(define (engine-markdown-note b)
  (define d (send b local-ref 'document #f))
  (and (engine-document? d)
       (with-handlers ([exn:fail? (lambda (e) #f)]) (state-md-view (send d get-state)) #t)
       d))

;; The note's length in characters (md-view.rkt's long-note rule: the tab's text% holds no copy).
(define (engine-markdown-length d) (editor-state-length (send d get-state)))

;; 'formatted or 'source.
(define (engine-markdown-view d) (state-md-view (send d get-state)))

;; Switches the view; #t when it changed. Inside an edit group the switch waits for none: a group
;; carries only its own effects (document.rkt), so the view is not switched then (#f).
(define (set-engine-markdown-view! d view)
  (cond
    [(eq? view (engine-markdown-view d)) #f]
    [(send d in-edit-group?) #f]
    [else
     (doc-dispatch! (send d get-shared-doc) (md-view-transaction (send d get-state) view))
     (define v (send d current-view))
     (when v (send v refresh))
     #t]))
