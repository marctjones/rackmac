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
;;
;; A tab's view, for features that switch or remember it without requiring the Language (ENGINE-CUT commit 6):
;;
;;   (set-buffer-note-view! b view)        switches tab b to view through its mode's registered setter
;;                                         (Markdown's: md-view.rkt); #f, doing nothing, for a mode with none
;;   (register-note-view-setter! mode set) set: (buffer view) -> any
;;   'note-view-changed (buffer)           the hook run when a tab's view switched (frame.rkt's status bar
;;                                         and toolbar listen)
;;   "view for this path": the remembered view of a file, answered by whoever keeps it (the Library's recents):
;;   (register-note-view-memory! #:ref ref #:set set)   ref: path -> view or #f; set: path view -> any
;;   (remembered-note-view path)          -> 'formatted, 'source or #f (none registered, or nothing kept)
;;   (remember-note-view! path view)      tells the registered memory, if any
;;
;; How a document kind's panes show its views (ENGINE-CUT commit 5; document.rkt asks, by its kind; Markdown
;; registers 'markdown's in md-engine-view.rkt):
;;   (register-kind-views! kind #:deriver d #:visible-text vt #:switched sw)
;;     d:  view -> (state selection -> state): what an inactive pane in that view draws of the shared state
;;     vt: (state start end) -> (cons string index) or #f: what shows of [start, end) when it is not the text
;;     sw: (tab view) -> any: the tab's own record, after a pane taking focus switched the state's view
;;         (document.rkt runs 'note-view-changed itself, after it)
;;   (kind-views-ref kind) -> the registration or #f;  kind-views-deriver, -visible-text, -switched
;; Registrations made while an extension loads are undone when it unloads (owner.rkt's register-undo!).
(require racket/class "../text-lib.rkt" "engine-extensions.rkt" (only-in "../owner.rkt" register-undo!))
(provide note-view-effect note-view-transaction note-view-field state-note-view state-source-view?
         set-buffer-note-view! register-note-view-setter!
         register-note-view-memory! remembered-note-view remember-note-view!
         register-kind-views! kind-views-ref kind-views-deriver kind-views-visible-text kind-views-switched)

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

;; ---- a tab's view: the setter per mode ------------------------------------------------------------
(define view-setters (make-hasheq))   ; mode -> (buffer view) -> any

(define (register-note-view-setter! mode set)
  (define old (hash-ref view-setters mode #f))
  (hash-set! view-setters mode set)
  (register-undo! 'note-view-setter
                  (lambda () (if old (hash-set! view-setters mode old) (hash-remove! view-setters mode)))))

(define (set-buffer-note-view! b view)
  (unless (memq view '(formatted source)) (raise-argument-error 'set-buffer-note-view! "(or/c 'formatted 'source)" view))
  (define set (hash-ref view-setters (send b get-mode) #f))
  (and set (begin (set b view) #t)))

;; ---- view for this path: one memory, the Library's recents today ------------------------------------
(define memory #f)   ; #f or (cons ref set)

(define (register-note-view-memory! #:ref ref #:set set)
  (define old memory)
  (set! memory (cons ref set))
  (register-undo! 'note-view-memory (lambda () (set! memory old))))

(define (remembered-note-view path)
  (define v (and memory ((car memory) path)))
  (and (memq v '(formatted source)) v))

(define (remember-note-view! path view)
  (when memory ((cdr memory) path view)))

;; ---- how a kind's panes show its views ------------------------------------------------------------------
(struct kind-views (deriver visible-text switched))
(define kinds-views (make-hasheq))   ; kind -> kind-views

(define (register-kind-views! kind #:deriver deriver #:visible-text visible-text #:switched switched)
  (define old (hash-ref kinds-views kind #f))
  (hash-set! kinds-views kind (kind-views deriver visible-text switched))
  (register-undo! 'kind-views
                  (lambda () (if old (hash-set! kinds-views kind old) (hash-remove! kinds-views kind)))))

(define (kind-views-ref kind) (hash-ref kinds-views kind #f))
