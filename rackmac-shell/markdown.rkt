#lang racket/base
;; `(require rackmac/markdown)` in a part with (documents read): a note as a tree, and what is read from one. The names of rackmac-markdown/main.rkt start with md: here, as they do in Rackmac.
;; Nothing here registers anything: how a note looks and what is done with it is the part's (rackmac-parts/markdown).
;;
;; Each `add-…!` is what the part does not do itself yet (rackmac #1036). What it registers runs as the shell (markdown-as-shell.rkt), and it goes when that is in the part.
(require (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/footnotes.rkt"
         (only-in "../rackmac-markdown/entities.rkt" match-entity) (only-in "../rackmac-markdown/headings.rkt" inlines->text) (only-in "../rackmac-markdown/links.rkt" link-at)
         (only-in "../rackmac-markdown/outline.rkt" builtin-workflow item-line-field-value item-line-form item-line-keyword item-line-kind note-workflow outline-item outline-item-item outline-item-pos
                  outline-item-workflow outline-items outline-tasks parse-item-line priorities remove-item-field set-item-field) (only-in "../rackmac-markdown/tables.rkt" blocks-in)
         (only-in "../rackmac-sheets/chart.rkt" chart-words chart?) (only-in "../rackmac-elements/handed.rkt" hand)
         (only-in "../rackmac-kernel/main.rkt" context-record) (only-in "commands.rkt" read-only-document?) (only-in "code-apart.rkt") (only-in "date-words.rkt" due-in-numbers fixed-task-line) (only-in "explanation.rkt") (only-in "task-explained.rkt" explained near-miss)
         (only-in "note-tasks.rkt" due-from line-edits moved-to task-on) "markdown-parse.rkt" "note-blocks.rkt" (only-in "note-links.rkt" wiki-target)
         "markdown-links.rkt" "markdown-headings.rkt"
         "markdown-table-commands.rkt" "markdown-formulas.rkt" "markdown-view-commands.rkt"
         "markdown-arrivals.rkt" "markdown-footnotes.rkt" "markdown-properties.rkt" "note-copies.rkt" "../rackmac-notes/view-table.rkt"
         (only-in "../rackmac-notes/view-query.rkt" answer-found answer-groups group-rows row-record)
         (only-in "markdown-table.rkt" table-in-text-type table-shown?) (only-in "markdown-view.rkt" view-in-text-type))
(provide (all-from-out "../rackmac-markdown/main.rkt" "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/footnotes.rkt" "markdown-parse.rkt" "note-blocks.rkt" "note-copies.rkt" "../rackmac-notes/view-table.rkt")
         match-entity inlines->text link-at item-line-form item-line-keyword outline-item-item outline-item-pos outline-items blocks-in
         ;; the line of a task: what it says, what is to become of it, and what differs
         builtin-workflow item-line-field-value item-line-kind note-workflow outline-item outline-item-workflow outline-tasks parse-item-line priorities remove-item-field set-item-field
         due-in-numbers fixed-task-line explained near-miss due-from line-edits moved-to task-on chart? chart-words
         read-only-document? can-be-changed? wiki-target
         answer-found answer-groups group-rows row-record      ; of what a view answers
         ;; until the elements of tables and views are the part's
         table-in-text-type table-shown? view-in-text-type (rename-out [hand kept-as-handed])
         add-markdown-links! add-markdown-headings!
         add-markdown-table-commands! add-markdown-formulas! add-markdown-view-commands!
         add-markdown-arrivals! add-markdown-footnotes! add-markdown-properties!)

;; Whether the document of a context may be changed.
(define (can-be-changed? ctx) (let ([record (context-record ctx)]) (and record (not (read-only-document? record)))))
