#lang rackmac/part
;; Markdown notes: the kind, how a note looks, and the commands for it. The parse is rackmac-markdown/. The look and the
;; commands are registered here, so they go with this part. What draws a table, a chart, a diagram or a view in a note is
;; rackmac/markdown, which has names a part does not.
(require rackmac/markdown)
(provide start)

(define (start _grants)
  (add-markdown-kind!)
  (add-markdown-commands!)
  (add-markdown-links!)
  (add-markdown-headings!)
  (add-markdown-tasks!)
  (add-markdown-table-commands!)
  (add-markdown-formulas!)
  (add-markdown-view-commands!)
  (add-markdown-code!)
  (add-markdown-arrivals!)
  (add-markdown-footnotes!)
  (add-markdown-properties!)
  (add-markdown-results!)
  (add-markdown-word!)
  (add-markdown-web!)
  (add-note-from-word!))
