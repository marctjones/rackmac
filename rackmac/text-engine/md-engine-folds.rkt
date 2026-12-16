#lang racket/base
;; Folds and the front-matter summary for Markdown in the engine's view: F2's file (docs/TEXT-ENGINE-
;; DESIGN.md §8, Phase 4, F0 "Who owns which part of view.rkt"). F0 puts here only what proves a
;; Markdown fold is a `replace` decoration over a section's range: `fold-section-transaction`, which
;; folds the section under the heading at a position, from the end of the heading's line to the end
;; of the section (the line before the next heading of the same or a higher level), with the fold
;; field's effect (layout.rkt), so it maps through edits and the caret steps over it like any fold.
;; The view draws it as the "…" chip, its default for a replace with no kind of its own.
;;
;; F2 adds the commands and the disclosure in the gutter, unfolding (an effect that removes a
;; fold; the fold field has none yet), reading the sections from the structure field instead of
;; scanning lines, a kind of its own for a section fold if it should look different from plain
;; text's, and the front-matter summary as a replace decoration with a kind that draws the summary.
(require "../text-lib.rkt" "layout.rkt")
(provide section-range fold-section-transaction)

;; The heading level of line l (1..6), or #f.
(define (level t l)
  (define m (regexp-match #rx"^(#+)[ \t]+[^ \t]" (text-ref-string t (text-line->offset t l) (text-line-end t l))))
  (and m (<= (string-length (cadr m)) 6) (string-length (cadr m))))

;; The range a fold of the section under the heading on pos's line hides: (cons from to), or #f
;; when pos is not on a heading or the section is empty.
(define (section-range s pos)
  (define t (editor-state-text s))
  (define l0 (text-offset->line t pos))
  (define n (level t l0))
  (and n
       (let* ([last (let loop ([l (add1 l0)] [last l0])
                      (cond [(> l (text-line-count t)) last]
                            [(let ([k (level t l)]) (and k (<= k n))) last]
                            [else (loop (add1 l) l)]))]
              ;; drop blank lines at the section's end, so the next heading keeps its space
              [last (let loop ([l last])
                      (if (and (> l l0) (= (text-line->offset t l) (text-line-end t l))) (loop (sub1 l)) l))])
         (and (> last l0) (cons (text-line-end t l0) (text-line-end t last))))))

;; A transaction folding the section under the heading on pos's line, or #f.
(define (fold-section-transaction s pos)
  (define r (section-range s pos))
  (and r (make-transaction s #:effects (list (effect fold-effect r)))))
