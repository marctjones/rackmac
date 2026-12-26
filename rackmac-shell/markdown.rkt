#lang racket/base
;; `(require rackmac/markdown)` in a part: the parse of a note, and what is worked out from that parse.
;; It reads a string and gives values. The Markdown part owns the kind, the look, and the commands.
(require (prefix-in md: "../rackmac-markdown/main.rkt")
         "../rackmac-markdown/tables.rkt"
         "../rackmac-markdown/flowchart.rkt"
         "../rackmac-markdown/outline.rkt"
         (only-in "../rackmac-markdown/links.rkt" link-at)
         (only-in "../rackmac-markdown/headings.rkt" doc-heading-text inlines->text)
         (only-in "../rackmac-markdown/index.rkt" document-headings)
         "../rackmac-notes/table-formulas.rkt"
         "../rackmac-notes/view-query.rkt"
         "../rackmac-notes/view-table.rkt"
         "../rackmac-sheets/chart.rkt"
         (only-in "../rackmac-sheets/kinds.rkt" written-number)
         (only-in "../rackmac-sheets/number-format.rkt" general-format parse-number-format)
         (only-in "../rackmac-notes/expression.rkt" iso->number number->iso)
         (only-in "../rackmac-notes/habits.rkt" streak))
(provide (all-from-out "../rackmac-markdown/main.rkt")
         (all-from-out "../rackmac-markdown/tables.rkt")
         (all-from-out "../rackmac-markdown/flowchart.rkt")
         (all-from-out "../rackmac-markdown/outline.rkt")
         (all-from-out "../rackmac-notes/table-formulas.rkt")
         (except-out (all-from-out "../rackmac-notes/view-query.rkt") row)
         (all-from-out "../rackmac-notes/view-table.rkt")
         (all-from-out "../rackmac-sheets/chart.rkt")
         link-at doc-heading-text inlines->text document-headings
         written-number general-format parse-number-format
         iso->number number->iso streak)
