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
         (only-in "../text-lib.rkt" editor-state-length editor-state-text state-decorations
                  apply-transaction make-transaction)
         (only-in "../hook.rkt" run-hook)
         (only-in "view.rkt" doc-dispatch!)
         (only-in "note-view.rkt" register-kind-views!)
         (only-in "md-engine-styles.rkt" md-view-transaction state-md-view)
         (only-in "md-engine-edit.rkt" md-visible-text))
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

;; ---- how a note's panes show its views (note-view.rkt's register-kind-views!; was document.rkt's) --------
;; What an inactive pane draws, for a shared state s and its own selection sel: s in the pane's own view
;; (Formatted or Source), with sel, so what follows the caret (the inline markup shown around it) follows its
;; own. The view is applied again only when s changed more than what follows the selection (the text, or a
;; decoration set other than the inline one): a caret moved in the active pane costs the inline field's update,
;; not a restyle of the note.
;; s's view, or #f for a state without Markdown's field (a pane kept its deriver while the kind changed).
(define (view-of s) (with-handlers ([exn:fail? (lambda (e) #f)]) (state-md-view s)))
(define (markdown-deriver mode)
  (define base-of #f) (define base #f)
  (define (sets s) (for/list ([p (in-list (state-decorations s))] #:unless (eq? (car p) 'md-inline)) (cdr p)))
  (lambda (s sel)
    (unless (and base-of (eq? (editor-state-text s) (editor-state-text base-of))
                 ;; a provider added or removed (an extension loaded with the tab open): derive again
                 (let ([a (sets s)] [b (sets base-of)]) (and (= (length a) (length b)) (andmap eq? a b))))
      (set! base (if (eq? (view-of s) mode) s (apply-transaction s (md-view-transaction s mode))))
      (set! base-of s))
    (apply-transaction base (make-transaction base #:selection sel))))

(register-kind-views! 'markdown
  #:deriver markdown-deriver
  ;; Formatted hides markup: the find bar searches what shows (md-engine-edit.rkt)
  #:visible-text md-visible-text
  ;; the tab's record of the view (md-view.rkt: the status segment, View's checkmark), and Markdown's own hook
  #:switched (lambda (tab mode)
               (send tab local-set! 'markdown-view mode)
               (run-hook 'markdown-view-changed tab)))     ; headings.rkt
