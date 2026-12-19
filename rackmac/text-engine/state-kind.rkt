#lang racket/base
;; Which kind of engine document a state is ('plain-text, 'markdown, 'code, 'docling: engine-document%'s kind), as a
;; field of the state (ENGINE-CUT 4): the key the view's edit planners and clipboard filters are registered under
;; (edit-planners.rkt). In the state, not the document, so every view of a state finds it, a test's or a tool's too.
;; Pure (no GUI).
;;
;; text-engine/document.rkt puts the field in every state it makes (make-engine-state, under current-state-kind) and
;; sets it with state-kind-effect when the document's kind changes (set-kind!). A state without the field (a table's,
;; a bare make-editor-state) has no kind: no planner applies to it.
(require "../text-lib.rkt")
(provide state-kind-field state-kind-effect state-kind current-state-kind)

(define current-state-kind (make-parameter 'plain-text))

;; value: the kind (a symbol); no position in it
(define state-kind-effect (effect-type 'state-kind))

(define state-kind-field
  (state-field 'state-kind
               #:init (lambda (s) (current-state-kind))
               #:update (lambda (v tr s)
                          (or (for/last ([e (in-list (transaction-effects tr))] #:when (effect-of? e state-kind-effect))
                                (effect-value e))
                              v))))

;; s's kind, or #f for a state without the field
(define (state-kind s) (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s state-kind-field)))
