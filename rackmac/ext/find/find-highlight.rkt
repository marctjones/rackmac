#lang racket/base
;; Highlight-all for the find bar (RM-109): while the Find bar is open with a match, every
;; occurrence gets a light background wash (`match`); the one the caret is on (the active
;; match, which also carries the ordinary text selection) gets the stronger `match-current`
;; wash plus a thicker outline, so it is never distinguished by color alone
;; (the old UI design §1.2 (git history)). A document in the text engine gets its matches as `mark`
;; decorations in its state (set-find-highlights!), which its view draws (mark-style.rkt's 'match).
(require racket/class
         ;; Find's matches in the engine: the field, its provider and the 'match mark kind register there
         (only-in "find-marks.rkt"))
(provide set-find-highlights! clear-find-highlights! find-highlight-ranges)


;; For a document of the engine (one with set-kind-marks!, text-engine/document.rkt), the ranges
;; are the state's 'match marks (find-marks.rkt's field), mapped through every edit since they were set.
;; A document without one (a .docx) shows none.
(define (find-highlight-ranges b)
  (if (engine-marks? b) (send b kind-mark-ranges 'match) '()))
(define (engine-marks? b) (object-method-arity-includes? b 'set-kind-marks! 2))

;; `ranges` replaces whatever was highlighted for `b`. Called every time the find bar
;; recomputes its matches, so an empty query or a query with no matches clears the wash on its
;; own -- callers never need a separate "clear" case for those (find-bar.rkt: recompute-matches!).
;; The document puts them in its state as `mark` decorations, which its view draws and maps through
;; each edit (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3, step 3).
(define (set-find-highlights! b ranges)
  (when (engine-marks? b) (send b set-kind-marks! 'match (or ranges '()))))

(define (clear-find-highlights! b) (set-find-highlights! b '()))
