#lang rackmac/part
;; Markdown notes: the kind and how a note looks (kind.rkt, look.rkt), what shows in one in place of a table or a block of code (stands.rkt, table.rkt, view.rkt, chart.rkt, diagram.rkt), and the commands for it. A copy
;; of this part carries them. rackmac/markdown reads a note.
(require "arrivals.rkt" "code.rkt" "exports.rkt" "footnotes.rkt" "format.rkt" "formulas.rkt" "headings.rkt" "imports.rkt" "kind.rkt" "links.rkt" "properties.rkt" "table-commands.rkt" "tasks.rkt" "view-commands.rkt")
(provide start)

(define (start _grants)
  (add-kind!)
  (add-formatting!)
  (add-links!)
  (add-headings!)
  (add-tasks!)
  (add-table-commands!)
  (add-formulas!)
  (add-view-commands!)
  (add-code!)
  (add-arrivals!)
  (add-footnotes!)
  (add-properties!)
  (add-exports!)
  (add-imports!))
