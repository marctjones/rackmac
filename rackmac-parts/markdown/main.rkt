#lang rackmac/part
;; Markdown notes: the kind, how a note looks, and the commands for it. The parse is rackmac/markdown, which reads a string.
;; The look and the commands are modules of this part, so they go with it, and they run as this part.
(require "markdown-kind.rkt" "markdown-commands.rkt" "markdown-links.rkt" "markdown-headings.rkt"
         "markdown-tasks.rkt" "markdown-table-commands.rkt" "markdown-formulas.rkt"
         "markdown-view-commands.rkt" "markdown-code.rkt" "markdown-arrivals.rkt" "markdown-results.rkt")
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
  (add-markdown-results!))
