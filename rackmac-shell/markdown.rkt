#lang racket/base
;; `(require rackmac/markdown)` in a part with (documents read): a note as a tree, and what is read from one. The names of rackmac-markdown/main.rkt start with md: here, as they do in Rackmac.
;; Nothing here registers anything: how a note looks and what is done with it is the part's (rackmac-parts/markdown).
(require (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/footnotes.rkt"
         (only-in "../rackmac-markdown/entities.rkt" match-entity) (only-in "../rackmac-markdown/headings.rkt" inlines->text) (only-in "../rackmac-markdown/links.rkt" link-at)
         (only-in "../rackmac-markdown/outline.rkt" builtin-workflow item-line-field-value item-line-form item-line-keyword item-line-kind note-workflow outline-item outline-item-item outline-item-pos
                  outline-item-workflow outline-items outline-tasks parse-item-line priorities remove-item-field set-item-field) "../rackmac-markdown/tables.rkt"
         (only-in "../rackmac-sheets/chart.rkt" chart-words chart?) (only-in "../rackmac-elements/handed.rkt" hand)
         (only-in "commands.rkt" document-to-change? read-only-document? read-only-here?) "markdown-parse.rkt" "note-blocks.rkt" (only-in "note-doors.rkt") (only-in "note-fields.rkt") "note-formulas.rkt" (only-in "note-links.rkt" wiki-target) (only-in "view-asking.rkt" view-question-type)
         (only-in "../rackmac-markdown/index.rkt" document-headings) (only-in "brought-in.rkt" as-target copied-as-html) (only-in "links.rkt" slug web-address?) (only-in "typed-address.rkt" typed-address)
         (only-in "code-apart.rkt") (only-in "date-words.rkt" due-in-numbers fixed-task-line) (only-in "explanation.rkt") (only-in "note-tasks.rkt" due-from line-edits moved-to task-on)
         (only-in "task-explained.rkt" explained near-miss)
         "note-copies.rkt" (only-in "../rackmac-notes/view-query.rkt" answer-found answer-groups group-rows row-record) "../rackmac-notes/view-table.rkt"
         (only-in "markdown-table.rkt" table-in-text-type table-shown?) (only-in "markdown-view.rkt" view-in-text-type))
(provide (all-from-out "../rackmac-markdown/main.rkt" "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/footnotes.rkt" "markdown-parse.rkt" "note-blocks.rkt" "../rackmac-markdown/tables.rkt" "note-formulas.rkt" "note-copies.rkt" "../rackmac-notes/view-table.rkt")
         match-entity inlines->text link-at item-line-form item-line-keyword outline-item-item outline-item-pos outline-items chart? chart-words
         ;; the line of a task: what it says, what is to become of it, and what differs
         builtin-workflow item-line-field-value item-line-kind note-workflow outline-item outline-item-workflow outline-tasks parse-item-line priorities remove-item-field set-item-field
         due-in-numbers fixed-task-line explained near-miss due-from line-edits moved-to task-on
         answer-found answer-groups group-rows row-record      ; of what a view answers
         document-to-change? read-only-document? wiki-target view-question-type
         read-only-here? document-headings as-target copied-as-html slug web-address? typed-address
         ;; until the elements of tables and views are the part's
         table-in-text-type table-shown? view-in-text-type (rename-out [hand kept-as-handed]))
