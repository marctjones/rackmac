#lang racket/base
;; `(require rackmac/markdown)` in a part with (documents read): a note as a tree, and what is read from one. The names of rackmac-markdown/main.rkt start with md: here, as they do in Rackmac.
;; Nothing here registers anything: how a note looks and what is done with it is the part's (rackmac-parts/markdown).
;;
;; Each `add-…!` is what the part does not do itself yet (rackmac #1036). What it registers runs as the shell (markdown-as-shell.rkt), and it goes when that is in the part.
(require (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/footnotes.rkt"
         (only-in "../rackmac-markdown/entities.rkt" match-entity) (only-in "../rackmac-markdown/headings.rkt" inlines->text) (only-in "../rackmac-markdown/links.rkt" link-at)
         (only-in "../rackmac-markdown/outline.rkt" item-line-form item-line-keyword outline-item-item outline-item-pos outline-items) (only-in "../rackmac-markdown/tables.rkt" blocks-in cell-words-inlines lines->table-source same-cell? table-grid table-place->position table-position->place table-positions->places
                  table-source-between table-source-edits table-source-in table-source-out table-source-table table-source-text)
         (only-in "../rackmac-sheets/chart.rkt" chart-words chart?)
         (only-in "commands.rkt" read-only-document?) "markdown-parse.rkt" "note-blocks.rkt" (only-in "note-links.rkt" wiki-target)
         "markdown-commands.rkt" "markdown-links.rkt" "markdown-headings.rkt" "markdown-tasks.rkt"
         "markdown-table-commands.rkt" "markdown-formulas.rkt" "markdown-view-commands.rkt" "markdown-code.rkt"
         "markdown-arrivals.rkt" "markdown-footnotes.rkt" "markdown-properties.rkt" "markdown-results.rkt" "markdown-web.rkt" "markdown-word.rkt" "note-from-word.rkt")
(provide (all-from-out "../rackmac-markdown/main.rkt" "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/footnotes.rkt" "markdown-parse.rkt" "note-blocks.rkt")
         match-entity inlines->text link-at item-line-form item-line-keyword outline-item-item outline-item-pos outline-items blocks-in chart? chart-words
         read-only-document? wiki-target
         ;; the cells of a table, and what of its lines another word in one changes
         cell-words-inlines lines->table-source same-cell? table-grid table-place->position table-position->place table-positions->places
         table-source-between table-source-edits table-source-in table-source-out table-source-table table-source-text
         add-markdown-commands! add-markdown-links! add-markdown-headings! add-markdown-tasks!
         add-markdown-table-commands! add-markdown-formulas! add-markdown-view-commands! add-markdown-code!
         add-markdown-arrivals! add-markdown-footnotes! add-markdown-properties! add-markdown-results! add-markdown-web! add-markdown-word! add-note-from-word!)
