#lang racket/base
;; `(require rackmac/markdown)` in a part: what a Markdown note is made with, and the registrations the Markdown part
;; makes when it starts. The parse stays in rackmac-markdown/. Drawing a table, a chart, a diagram and a view stays here,
;; since those use names a part does not have.
(require "markdown-kind.rkt" "markdown-commands.rkt" "markdown-links.rkt" "markdown-headings.rkt" "markdown-tasks.rkt"
         "markdown-table-commands.rkt" "markdown-formulas.rkt" "markdown-view-commands.rkt" "markdown-code.rkt"
         "markdown-arrivals.rkt" "markdown-footnotes.rkt" "markdown-properties.rkt" "markdown-results.rkt" "markdown-web.rkt" "markdown-word.rkt" "note-from-word.rkt")
(provide add-markdown-kind! add-markdown-commands! add-markdown-links! add-markdown-headings! add-markdown-tasks!
         add-markdown-table-commands! add-markdown-formulas! add-markdown-view-commands! add-markdown-code!
         add-markdown-arrivals! add-markdown-footnotes! add-markdown-properties! add-markdown-results! add-markdown-web! add-markdown-word! add-note-from-word!)
