#lang racket/base
;; Markdown's public library (MD-LIB, docs/MARKDOWN-API-DESIGN.md; PLAN-2026-12-18-BEYOND-EMACS.md §4, wave 7):
;; the one door an extension uses to read and edit a Markdown note. Require it beside rackmac/api:
;;
;;   (require rackmac/api rackmac/ext/markdown/api)
;;
;; It holds the parsed note (the node vocabulary, `parse-document`, `block-at`, `style-runs`), the list and
;; format edits, heading keywords, links and front matter. It is a library, not a feature: the code stays in
;; rackmac-markdown/ and in md-doc.rkt and md-heading-state.rkt beside it, and this module only RE-EXPORTS.
;; Nothing is defined here but two wrappers (`edit`, `run`) that give a constructor a contract. Since Markdown's move
;; it is the Markdown extension's api.rkt (fast path rule 4): another extension that requires it gets the loaded
;; Markdown's instance, and ext/markdown/main.rkt does not require it (an extension that wants it says so).
;;
;; Every export is exactly one of:
;;  * a function under a contract (`contract-out` here, or already so in rackmac-markdown/main.rkt and re-exported
;;    as it is, so it is not wrapped twice);
;;  * a STRUCT ACCESSOR OR PREDICATE, bare on purpose. A reader such as `block-start` is called hundreds of
;;    thousands of times when a view walks a long note (386 000 calls for a 312 KB note), and a contract wrapper
;;    costs about 35 ns a call whatever it checks (6 ms bare against 18 to 23 ms contracted for that walk, median
;;    of 61 rounds; docs/MARKDOWN-API-DESIGN.md §4). The struct already refuses a wrong argument and names its
;;    predicate. tests/api-contract-lint-test.rkt holds this: it checks each bare export on the instantiated module
;;    with `struct-accessor-procedure?` and `struct-predicate-procedure?`, and lets nothing else through;
;;  * one of the three `extension-set` values (`all-extensions`, `no-extensions`, `gfm-extensions`).
;;
;; Left out on purpose (docs/MARKDOWN-API-DESIGN.md §2): the incremental parser (the engine keeps the tree: read
;; it with `current-md-document`), layout and role tables, every constructor but `edit` and `run`.
(require racket/contract/base
         (only-in "../../buffer-caret.rkt" text-buffer?)
         (rename-in (only-in "../../../rackmac-markdown/main.rkt" edit run) [edit ast:edit] [run ast:run])
         (except-in "../../../rackmac-markdown/main.rkt" edit run)
         ;; the style words (STYLE-WORDS): the role stacks folded into what the text looks like
         (only-in "../../text-engine/role-styles.rkt" fx? fx-size fx-bold? fx-italic? fx-face fx-fg fx-bg fx-underline
                  plain-fx apply-role stack->fx fx->text-style fx->mark-style)
         (only-in "../../text-engine/view-kinds.rkt" text-style?)
         (only-in "../../text-engine/mark-style.rkt" mark-style?)
         (only-in "md-doc.rkt" current-md-document apply-md-edits!)
         (only-in "md-heading-state.rkt" cycle-heading-keyword-edits heading-line-at?
                  heading-keyword-style-role document-workflow)
         (only-in "../../../rackmac-markdown/links.rkt" link-target-at resolve-link)
         ;; the outline grammar (docs/OUTLINE-FORMAT.md): a task's state change on a note's text, contracted there
         (only-in "../../../rackmac-markdown/outline.rkt" change-task-state task-change? task-change-line task-change-old
                  task-change-new task-change-kind task-change-keyword task-change-title task-change-id
                  task-change-repeated?)
         ;; a note's workflow (docs/OUTLINE-FORMAT.md, decision 3), contracted there
         (only-in "../../../rackmac-markdown/workflow.rkt" workflow? workflow-keywords workflow-kind)
         ;; the two pure modules the door re-exports as they are (docs/MARKDOWN-API-DESIGN.md §5): their own files
         ;; stay uncontracted, so md-tables.rkt's calls cost what they cost; the contracts are on this provide
         (only-in "md-outline.rkt" outline-heading? outline-heading-level outline-heading-start outline-heading-end
                  document-outline previous-sibling next-sibling heading-subtree-end)
         (only-in "md-table-model.rkt" table-at? table-at-t table-at-row table-at-col table-at-caret
                  extract-header extract-rows render-table tab-target row-blank? list-insert blank-row
                  insert-row-above insert-row-below delete-row insert-column-left insert-column-right
                  delete-column column-ascending? sort-by-column))

(define nat exact-nonnegative-integer?)

;; a pipe table as lists of cell strings (md-table-model.rkt): the header, the rows, the column alignments, and
;; where the caret is: a row ('header, 'delimiter, or a 0-based data row) and a column
(define cells/c (listof string?))
(define rows/c (listof cells/c))
(define aligns/c (listof (or/c 'left 'right 'center #f)))
(define row/c (or/c 'header 'delimiter nat))
;; what an edit command gives back: the three lists, then the caret's row and column
(define table-op/c
  (-> cells/c rows/c aligns/c row/c nat (values cells/c rows/c aligns/c row/c nat)))

;; the two constructors, under contracts: an extension builds edits (heading keywords, its own format commands)
;; and cuts style runs (a view that splits a run at a table cell)
(define (edit start end text) (ast:edit start end text))
(define (run start end roles node) (ast:run start end roles node))

(provide
 ;; ---- parse and read ----------------------------------------------------------------------------------
 ;; already under contracts in rackmac-markdown/main.rkt
 parse-document document-blocks block-at block-inlines style-runs offset->line+col line+col->offset
 ;; the three extension sets (values)
 all-extensions no-extensions gfm-extensions extension-set?
 ;; document and block nodes
 document? document-text document-children document-extensions
 block? block-start block-end block-tokens
 paragraph? heading? heading-level heading-setext? heading-keyword
 thematic-break?
 code-block? code-block-fenced? code-block-fence-char code-block-info code-block-lines
 html-block? html-block-kind html-block-lines
 block-quote? block-quote-children
 list-block? list-block-ordered? list-block-start-number list-block-delimiter list-block-tight? list-block-children
 list-item? list-item-marker-end list-item-content-indent list-item-task list-item-children
 link-ref-def? link-ref-def-label link-ref-def-dest link-ref-def-title
 table? table-alignments table-head table-rows table-cell?
 front-matter? front-matter-fields front-matter-skipped
 ;; inline nodes
 inline? inline-start inline-end inline-tokens
 ;; the inline text node's predicate is `md-text?`: `text?` is rackmac/text-api's (the immutable text)
 (rename-out [text? md-text?]) text-value soft-break? hard-break?
 emph? emph-children strong? strong-children strike? strike-children
 code-span? code-span-value
 link? link-kind link-dest link-title link-children link-label
 image? image-kind image-dest image-title image-children image-label
 raw-html? wiki-link? wiki-link-target wiki-link-heading wiki-link-alias
 tag? tag-name date-ref? date-ref-date date-ref-keyword
 state-keyword? state-keyword-keyword
 ;; markup tokens
 token? token-role token-start token-end
 ;; style runs and the parse's change report
 run? run-start run-end run-roles run-node
 ;; ---- the style words (text-engine/role-styles.rkt): a role stack folded into what the text looks like ----------
 ;; the effects struct's predicate and readers and the empty effects, bare like the nodes (hot: one fold a run)
 fx? fx-bg fx-bold? fx-face fx-fg fx-italic? fx-size fx-underline plain-fx
 change-report? change-report-blocks change-report-ranges change-report-refmap-changed? change-report-structure-changed?
 ;; ---- edits ----------------------------------------------------------------------------------------------
 edit? edit-start edit-end edit-text
 apply-edits normalize-edits map-position
 toggle-emphasis-edits set-heading-level-edits toggle-list-edits toggle-quote-edits
 list-enter-edits indent-list-edits outdent-list-edits toggle-task-edits set-task-edits
 ;; ---- front matter, on text (rackmac-markdown/edits.rkt) ------------------------------------------------------
 front-matter-field front-matter-field-edit
 ;; ---- tasks (rackmac-markdown/outline.rkt): a task moved to another state on line N of a note's text, with
 ;; the workflow that applies there; repeats advance on the same line. Contracted there; the result's readers bare
 change-task-state task-change? task-change-line task-change-old task-change-new task-change-kind
 task-change-keyword task-change-title task-change-id task-change-repeated?
 ;; a note's workflow (rackmac-markdown/workflow.rkt): its keywords, and the group of one
 workflow? workflow-keywords workflow-kind
 ;; ---- the heading outline and the pipe-table model (md-outline.rkt, md-table-model.rkt) ----------------------
 ;; the two structs' readers and predicates (the constructors stay in their files) are bare like the nodes
 outline-heading? outline-heading-level outline-heading-start outline-heading-end
 table-at? table-at-t table-at-row table-at-col
 (contract-out
  ;; the wrappers above
  [edit (-> nat nat string? edit?)]
  [run (-> nat nat (listof symbol?) any/c run?)]
  [leaf-block? (-> any/c boolean?)]
  ;; the style words: one role onto the effects so far, a whole stack (outermost first), and the effects as the
  ;; text-style (font, ink) and the mark-style (background, underline) a view draws with, or #f for none
  [apply-role (-> fx? symbol? fx?)]
  [stack->fx (-> (listof symbol?) fx?)]
  [fx->text-style (-> fx? (or/c text-style? #f))]
  [fx->mark-style (-> fx? (or/c mark-style? #f))]
  ;; the tab's parse, kept by the engine in every transaction (a parse of its text for another Language), and
  ;; edits applied to the tab as one undo step, last first (md-doc.rkt)
  [current-md-document (-> text-buffer? document?)]
  [apply-md-edits! (-> text-buffer? (listof edit?) any)]
  ;; heading keywords (md-heading-state.rkt): the Mark Done cycle and the colour of a keyword run
  [cycle-heading-keyword-edits (-> document? nat (listof edit?))]
  [heading-line-at? (-> document? nat boolean?)]
  [heading-keyword-style-role (-> any/c workflow? symbol?)]
  ;; the workflow a parsed note uses: its front matter `workflow:`, else the built-in one (#762)
  [document-workflow (-> document? workflow?)]
  ;; links (rackmac-markdown/links.rkt): the link under a position as written, and where a target points for a note at a path
  [link-target-at (-> document? nat (or/c string? #f))]
  [resolve-link (-> string? (or/c path-string? #f) (values symbol? (or/c string? path?)))]
  ;; the heading outline (md-outline.rkt): the top-level headings, and the subtree and sibling lookups on them
  [document-outline (-> document? (listof outline-heading?))]
  [heading-subtree-end (-> (listof outline-heading?) outline-heading? nat nat)]
  [next-sibling (-> (listof outline-heading?) outline-heading? (or/c outline-heading? #f))]
  [previous-sibling (-> (listof outline-heading?) outline-heading? (or/c outline-heading? #f))]
  ;; the pipe-table model (md-table-model.rkt): find the table at a position, read its cells, render it back,
  ;; and the row, column and sort operations on the three lists
  [table-at-caret (-> document? nat (or/c table-at? #f))]
  [extract-header (-> table? string? cells/c)]
  [extract-rows (-> table? string? rows/c)]
  [render-table (-> cells/c rows/c aligns/c (values string? any/c any/c))]
  [tab-target (-> nat nat row/c nat exact-integer? (values row/c nat boolean?))]
  [row-blank? (-> cells/c boolean?)]
  [list-insert (-> list? nat any/c list?)]
  [blank-row (-> nat cells/c)]
  [insert-row-above table-op/c]
  [insert-row-below table-op/c]
  [delete-row table-op/c]
  [insert-column-left table-op/c]
  [insert-column-right table-op/c]
  [delete-column table-op/c]
  [sort-by-column table-op/c]
  [column-ascending? (-> rows/c nat boolean?)]))
