#lang racket/base
;; Installs the structure field's provider on engine tabs by Language (TEXT-ENGINE-DESIGN §4.5, S2,
;; #555). An engine state starts with paragraphs (structure.rkt: a field's init cannot know the tab);
;; when a tab's document is attached, opened or reloaded, or its Language changes, this switches the state to
;; the Language's provider with an effect-only transaction: no undo step, the tab stays unmodified.
;; A backup restored (recovery.rkt: restore-backup! through the codec, then set-modified #t) is
;; caught by 'buffer-modified-changed; on a tab already on its provider that costs one lookup.
;;
;; text-engine/document.rkt requires this module (and through it structure.rkt, which registers the
;; field), so it must not require document.rkt back: it reaches the document by the methods every
;; engine document has (get-state, dispatch-effects!).
(require racket/class "structure.rkt" "../text-lib.rkt"
         (only-in "../hook.rkt" add-hook!)
         (only-in "../document-view.rkt" buffer-document))
(provide install-structure-provider!)

;; Switches b's engine state to its Language's provider, if it is not already on it. #t if it did.
(define (install-structure-provider! b)
  (define d (buffer-document b))
  (cond
    [(and (object? d) (not (eq? d b))
          (object-method-arity-includes? d 'get-state 0)
          (object-method-arity-includes? d 'dispatch-effects! 1))
     (define s (send d get-state))
     (define p (structure-provider-for (send b get-mode)))
     (cond
       [(and (state-has-structure? s) (not (eq? p (structure-provider (state-structure s)))))
        (send d dispatch-effects! (list (effect structure-provider-effect p)))
        #t]
       [else #f])]
    [else #f]))

(add-hook! 'after-open-file install-structure-provider!)
(add-hook! 'after-reload install-structure-provider!)
(add-hook! 'document-attached install-structure-provider!)   ; a tab new-buffer! makes
(add-hook! 'mode-changed install-structure-provider!)
(add-hook! 'buffer-modified-changed install-structure-provider!)
