#lang racket/base
;; One row of the Library sidebar's Outline, Linked From and extension sections (#298, #305): plain
;; data, rebuilt on every refresh. The sidebar (ui/sidebar.rkt) shows them in a Rally list-view,
;; indented by level; nothing here knows how they are drawn.
;;
;;   (outline-row level label data selectable? wrap?)   level: 1..6, 0 for an empty-state line
;;   (heading-row level label data)                      a row a click or Return acts on
;;   (empty-outline-row text)                            the section's "nothing here" line
(require racket/contract/base)
(provide (contract-out
          [struct outline-row ([level exact-nonnegative-integer?] [label string?] [data any/c]
                               [selectable? boolean?] [wrap? boolean?])]
          [heading-row (-> exact-nonnegative-integer? string? any/c outline-row?)]
          [empty-outline-row (-> string? outline-row?)]))

(struct outline-row (level label data selectable? wrap?) #:transparent)

(define (heading-row level label data) (outline-row level label data #t #f))
(define (empty-outline-row text) (outline-row 0 text #f #f #t))

(module+ test
  (require rackunit)
  (check-true (outline-row-selectable? (heading-row 2 "Intro" 'h)))
  (check-false (outline-row-selectable? (empty-outline-row "No headings")))
  (check-equal? (outline-row-level (empty-outline-row "x")) 0))
