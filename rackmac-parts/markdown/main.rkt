#lang rackmac/part
;; Markdown notes: the kind and how a note looks (kind.rkt, look.rkt), what shows in one in place of a table or a block of code (stands.rkt, table.rkt, view.rkt, chart.rkt, diagram.rkt), and the commands for it. A copy
;; of this part carries them. rackmac/markdown reads a note. Each add-markdown-…! is a piece that still runs as the shell (#1036).
(require rackmac/markdown "arrivals.rkt" "footnotes.rkt" "formulas.rkt" "headings.rkt" "kind.rkt" "links.rkt" "properties.rkt" "table-commands.rkt" "view-commands.rkt")
(provide start)

(define (start _grants)
  (add-kind!)
  (add-markdown-commands!)
  (add-links!)
  (add-headings!)
  (add-markdown-tasks!)
  (add-table-commands!)
  (add-formulas!)
  (add-view-commands!)
  (add-markdown-code!)
  (add-arrivals!)
  (add-footnotes!)
  (add-properties!)
  (add-markdown-results!)
  (add-markdown-word!)
  (add-markdown-web!)
  (add-note-from-word!))
