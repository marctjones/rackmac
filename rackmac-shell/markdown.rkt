#lang racket/base
;; `(require rackmac/markdown)` in a part with (documents read): a note as a tree, and what is read from one. The names of rackmac-markdown/main.rkt start with md: here, as they do in Rackmac.
;; Nothing here registers anything: how a note looks and what is done with it is the part's (rackmac-parts/markdown).
;;
;; Each `add-…!` is what the part does not do itself yet (rackmac #1036). What it registers runs as the shell (markdown-as-shell.rkt), and it goes when that is in the part.
(require (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/footnotes.rkt"
         (only-in "../rackmac-markdown/entities.rkt" match-entity) (only-in "../rackmac-markdown/headings.rkt" inlines->text) (only-in "../rackmac-markdown/links.rkt" link-at)
         (only-in "../rackmac-markdown/outline.rkt" item-line-form item-line-keyword outline-item-item outline-item-pos outline-items) "../rackmac-markdown/tables.rkt"
         (only-in "../rackmac-sheets/chart.rkt" chart-words chart?) (only-in "../rackmac-elements/handed.rkt" hand)
         (only-in "commands.rkt" document-to-change? read-only-document?) "markdown-parse.rkt" "note-blocks.rkt" (only-in "note-doors.rkt") (only-in "note-fields.rkt") "note-formulas.rkt" (only-in "note-links.rkt" wiki-target) (only-in "view-asking.rkt" view-question-type)
         "markdown-commands.rkt" "markdown-links.rkt" "markdown-headings.rkt" "markdown-tasks.rkt"
         "markdown-code.rkt"
         "markdown-arrivals.rkt" "markdown-footnotes.rkt" "markdown-results.rkt" "markdown-web.rkt" "markdown-word.rkt" "note-from-word.rkt"
         (only-in "markdown-table.rkt" table-in-text-type table-shown?) (only-in "markdown-view.rkt" view-in-text-type))
(provide (all-from-out "../rackmac-markdown/main.rkt" "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/footnotes.rkt" "markdown-parse.rkt" "note-blocks.rkt" "../rackmac-markdown/tables.rkt" "note-formulas.rkt")
         match-entity inlines->text link-at item-line-form item-line-keyword outline-item-item outline-item-pos outline-items chart? chart-words
         document-to-change? read-only-document? wiki-target view-question-type
         ;; until the elements of tables and views are the part's
         table-in-text-type table-shown? view-in-text-type (rename-out [hand kept-as-handed])
         add-markdown-commands! add-markdown-links! add-markdown-headings! add-markdown-tasks!
         add-markdown-code!
         add-markdown-arrivals! add-markdown-footnotes! add-markdown-results! add-markdown-web! add-markdown-word! add-note-from-word!)
