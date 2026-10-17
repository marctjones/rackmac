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
(define (apply-edits! doc edits)
  (send doc begin-edit-sequence)
  (for ([e (in-list (reverse edits))])
    (send doc insert (edit-text e) (edit-start e) (edit-end e)))
  (send doc end-edit-sequence))
