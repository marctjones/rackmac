#lang racket/base
;; Which view a note's state is shown in, 'formatted or 'source (TEXT-API part 2, docs/TEXT-API-DESIGN.md §2).
;; Engine core: it requires only the text library and the extension registry, nothing of Markdown and no GUI,
;; so a public module and the Markdown features read "is this note shown as Source" without requiring a feature.
;;
;; The view is a state field set by one effect, `note-view-effect`, never by a character and never by undo
;; (`note-view-transaction`). md-engine-styles.rkt keeps its own copy of the view for its decoration sets and reads
;; the same effect, so the two cannot differ; this field is the one everything else asks. It is registered for the
;; 'markdown kind, the one kind with two views (DOC-KINDS can widen that).
;;
;;   (state-note-view s)    'formatted, 'source, or #f for a state without the field (plain text, code)
;;   (state-source-view? s) whether s is a note shown as Source
(require "../text-lib.rkt" "engine-extensions.rkt")
(provide note-view-effect note-view-transaction note-view-field state-note-view state-source-view?)

;; value: 'formatted or 'source
(define note-view-effect (effect-type 'md-view))

(define (note-view-transaction s view)
  (unless (memq view '(formatted source)) (raise-argument-error 'note-view-transaction "(or/c 'formatted 'source)" view))
  (make-transaction s #:effects (list (effect note-view-effect view))))

(define note-view-field
  (state-field 'note-view
               #:init (lambda (s) 'formatted)
               #:update (lambda (v tr s)
                          (or (for/last ([e (in-list (transaction-effects tr))] #:when (effect-of? e note-view-effect))
                                (effect-value e))
                              v))))

(register-engine-extension! 'markdown 'note-view note-view-field #:priority 150)

(define (state-note-view s)
  (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s note-view-field)))
(define (state-source-view? s) (eq? 'source (state-note-view s)))
