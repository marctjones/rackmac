#lang racket/base
;; Formatted styles for Markdown in the engine's view: F1's file (docs/TEXT-ENGINE-DESIGN.md §8, Phase 4,
;; F0 "Who owns which part of view.rkt"). F0 puts here only what proves the view draws several sizes
;; on one page: each ATX heading line (`#` to `######`) as a `mark` decoration whose spec is a
;; text-style (view-kinds.rkt) at that level's size, bold, in `heading`; its `#`s and the space after
;; them in `text-2` at the same size, as the Formatted view keeps markup visible (UI-DESIGN §2.2).
;;
;; F1 replaces the line scan with marks from the structure field (structure.rkt's Markdown provider:
;; its change report says which ranges to restyle) and adds every other role md-style.rkt knows
;; (emphasis, code, links, tables, quotes, the heading keywords), as text-styles. Nothing outside
;; this file changes for that: the view draws any text-style mark from any provider.
(require racket/string "../text-lib.rkt" "line-decorations.rkt" "view-kinds.rkt" "engine-extensions.rkt"
         (only-in "../doc-style.rkt" heading-size))
(provide md-styles-extension md-styles-field heading-text-style)

;; Level n's style. The sizes are doc-style.rkt's, shared with the Formatted view on text%.
(define (heading-text-style n) (text-style (heading-size n) #t #f #f 'heading))
(define markup-style (text-style 1.0 #f #f #f 'text-2))

(define (scan t from to)
  (define line (text-ref-string t from to))
  (define m (regexp-match-positions #rx"^(#+)[ \t]+[^ \t]" line))
  (cond
    [(and m (<= (- (cdadr m) (caadr m)) 6) (< from to))
     (define n (- (cdadr m) (caadr m)))
     (define markup-end (+ from (sub1 (cdar m))))
     (list (decoration-mark from to (heading-text-style n))
           (decoration-mark from markup-end markup-style))]
    [else '()]))

(define-values (md-styles-extension md-styles-field) (line-decoration-extension 'md-styles scan))
(register-engine-extension! 'markdown 'md-styles md-styles-extension #:priority 200)
