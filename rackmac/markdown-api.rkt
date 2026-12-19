#lang racket/base
;; Markdown's public library (MD-LIB, docs/MARKDOWN-API-DESIGN.md; PLAN-2026-12-18-BEYOND-EMACS.md §4, wave 7):
;; the one door an extension uses to read and edit a Markdown note. Require it beside rackmac/api:
;;
;;   (require rackmac/api rackmac/markdown-api)
;;
;; It holds the parsed note (the node vocabulary, `parse-document`, `block-at`, `style-runs`), the list and
;; format edits, heading keywords, links and front matter. It is a library, not a feature: the code stays in
;; rackmac-markdown/ and in md-doc.rkt, md-links.rkt and md-heading-state.rkt, and this module only RE-EXPORTS.
;; Nothing is defined here but two wrappers (`edit`, `run`) that give a constructor a contract. eval.rkt lists
;; it as public and attaches the app's own instance to every extension (a second copy would make `document?` reject
;; the documents the app's engine parsed), and it refuses an extension that requires rackmac-markdown/ directly.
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
         (only-in "buffer-caret.rkt" text-buffer?)
         (rename-in (only-in "markdown-lib.rkt" edit run) [edit ast:edit] [run ast:run])
         (except-in "markdown-lib.rkt" edit run)
         (only-in "md-doc.rkt" current-md-document apply-md-edits!)
         (only-in "md-heading-state.rkt" cycle-heading-keyword-edits heading-line-at?
                  heading-keyword-style-role sync-heading-keywords!)
         (only-in "md-links.rkt" link-target-at resolve-link))

(define nat exact-nonnegative-integer?)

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
 front-matter? front-matter-fields
 ;; inline nodes
 inline? inline-start inline-end inline-tokens
 text? text-value soft-break? hard-break?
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
 change-report? change-report-blocks change-report-ranges change-report-refmap-changed? change-report-structure-changed?
 ;; ---- edits ----------------------------------------------------------------------------------------------
 edit? edit-start edit-end edit-text
 apply-edits normalize-edits map-position
 toggle-emphasis-edits set-heading-level-edits toggle-list-edits toggle-quote-edits
 list-enter-edits indent-list-edits outdent-list-edits toggle-task-edits set-task-edits
 ;; ---- front matter, on text (rackmac-markdown/edits.rkt) ------------------------------------------------------
 front-matter-field front-matter-field-edit
 (contract-out
  ;; the wrappers above
  [edit (-> nat nat string? edit?)]
  [run (-> nat nat (listof symbol?) any/c run?)]
  [leaf-block? (-> any/c boolean?)]
  ;; the tab's parse, kept by the engine in every transaction (a parse of its text for another Language), and
  ;; edits applied to the tab as one undo step, last first (md-doc.rkt)
  [current-md-document (-> text-buffer? document?)]
  [apply-md-edits! (-> text-buffer? (listof edit?) any)]
  ;; heading keywords (md-heading-state.rkt): the Mark Done cycle and the colour of a keyword run
  [cycle-heading-keyword-edits (-> document? nat (listof edit?))]
  [heading-line-at? (-> document? nat boolean?)]
  [heading-keyword-style-role (-> any/c symbol?)]
  [sync-heading-keywords! (-> any)]
  ;; links (md-links.rkt): the link under a position as written, and where a target points for a note at a path
  [link-target-at (-> document? nat (or/c string? #f))]
  [resolve-link (-> string? (or/c path-string? #f) (values symbol? (or/c string? path?)))]))
