#lang rackmac/part
;; Markdown notes: the kind and how a note looks (kind.rkt, look.rkt), what is drawn in one in place of a block of code (chart.rkt, diagram.rkt), and the commands for it. A copy
;; of this part carries them. rackmac/markdown reads a note. Each add-markdown-…! is a piece that still runs as the shell (#1036).
(require rackmac/markdown "arrivals.rkt" "footnotes.rkt" "headings.rkt" "kind.rkt" "links.rkt")
(provide start)

(define (start _grants)
  (add-kind!)
  (add-markdown-commands!)
  (add-links!)
  (add-headings!)
  (add-markdown-tasks!)
  (add-markdown-table-commands!)
  (add-markdown-formulas!)
  (add-markdown-view-commands!)
  (add-markdown-code!)
  (add-arrivals!)
  (add-footnotes!)
  (add-markdown-properties!)
  (add-markdown-results!)
  (add-markdown-word!)
  (add-markdown-web!)
  (add-note-from-word!))
