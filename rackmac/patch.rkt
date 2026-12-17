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
(provide edit edit? edit-start edit-end edit-text apply-edits map-position normalize-edits apply-edits!)

;; Last edit first inside one edit sequence, so earlier offsets stay valid and undo takes the whole
;; patch back at once (the same as md-doc.rkt's apply-md-edits!, which Markdown's commands use).
;; doc: a tab, or a document. A tab whose text is in the new engine holds none in its text%: the patch
;; goes to its document, whose edit sequence is one transaction (G2). #t if the patch was applied, #f
;; if the document refuses edits (read-only, locked), in which case nothing changed.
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
     #t]))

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
