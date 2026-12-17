#lang racket/base
;; The one patch library (DESIGN.md §1, Shared foundations item 5; docs/TEXT-FIRST-SURFACES-DESIGN.md
;; §2.4). A patch is a list of `edit`s, each replacing [start, end) of the OLD text by its text,
;; sorted and non-overlapping. They come from rackmac-markdown, which owns them and nothing in which
;; is specific to Markdown; this module is where the rest of the app gets them, so a text-first
;; grammar (settings, annotations) asks for patches here and never for the Markdown library.
;;
;;   normalize-edits  sort, merge insertions at one point, drop an edit that changes nothing
;;                    (GetPut for one edit: setting a value to itself writes nothing), raise on overlap
;;   apply-edits      the new string
;;   map-position     where a position of the old text lands in the new one
;;   apply-edits!     a patch applied to a document as one undo step
(require racket/class
         (only-in "markdown-lib.rkt" edit edit? edit-start edit-end edit-text
                  apply-edits map-position normalize-edits))
(provide edit edit? edit-start edit-end edit-text apply-edits map-position normalize-edits apply-edits!
         set-patch-refused-message!)

;; Last edit first inside one edit sequence, so earlier offsets stay valid and undo takes the whole
;; patch back at once (the same as md-doc.rkt's apply-md-edits!, which Markdown's commands use).
;; doc: a tab, or a document. A tab whose text is in the new engine holds none in its text%: the patch
;; goes to its document, whose edit sequence is one transaction (G2). #t if the patch was applied, #f
;; if the document refuses edits (read-only, locked), in which case nothing changed. In the engine the
;; transaction may also be refused at the group's end, whole (a filter: Docling's page guard refuses
;; an edit across a paragraph's head, a join or a table; an extension's filter): then #f too, and the
;; echo area says the patch was refused and why (#558). Inside an enclosing edit group the patch is
;; part of that group's one transaction, which has not been filtered yet: #t.
;; (Duck-typed: settings.rkt requires this module, so it cannot require buffer.rkt or the seam.)
(define (apply-edits! doc edits)
  (define d (text-target doc))
  (cond
    [(edit-refusal d) #f]
    [else
     (send d begin-edit-sequence)
     (dynamic-wind
      void
      (lambda ()
        (for ([e (in-list (reverse edits))])
          (send d insert (edit-text e) (edit-start e) (edit-end e))))
      (lambda () (send d end-edit-sequence)))
     (define why (and (object-method-arity-includes? d 'group-refusal 0)
                      (not (and (object-method-arity-includes? d 'in-edit-group? 0) (send d in-edit-group?)))
                      (send d group-refusal)))
     (cond
       [why (refused-message (format "The patch was refused, so nothing was changed: ~a"
                                     (if (equal? why "") "the document refused one of its edits." why)))
            #f]
       [else #t])]))

;; The echo area's message procedure (editor.rkt's `message`), set by the app; this module cannot
;; require editor.rkt (settings.rkt requires it). A parameter-free hook: one procedure for every thread.
(define refused-message (lambda (s) (log-warning "~a" s)))
(define (set-patch-refused-message! proc) (set! refused-message proc))

;; The tab's engine document when it has one (document-view.rkt keeps it in the tab's 'document
;; local; text-model<%>'s documents have text-replace!), else doc itself.
(define (text-target doc)
  (define attached (and (object-method-arity-includes? doc 'local-ref 2) (send doc local-ref 'document #f)))
  (if (and attached (object-method-arity-includes? attached 'text-replace! 3)) attached doc))

;; Why d would refuse the patch, or #f: the engine document's own answer; for a text%, a read-only
;; reason or a lock (text% would drop the edits without a word).
(define (edit-refusal d)
  (cond
    [(object-method-arity-includes? d 'edit-refusal 0) (send d edit-refusal)]
    [else (or (and (object-method-arity-includes? d 'read-only-reason 0) (send d read-only-reason))
              (and (object-method-arity-includes? d 'is-locked? 0) (send d is-locked?)))]))
