#lang racket/base
;; Markdown notes in the text engine (docs/TEXT-ENGINE-DESIGN.md §8, Phase 4, F0): a Markdown file
;; opens in this Language, markdown-mode, a child of text-mode, whose codec reads the bytes into an engine state of kind 'markdown, shown in the engine's
;; view with its decorations drawn: headings in their sizes, the prose at the measure, a task's
;; checkbox that a click ticks, an image's preview below its line (text-engine/md-engine-*.rkt).
;;
;; The only Markdown since wave 3 (K). Find's highlights and spell check work as in plain text's engine tabs (the engine's
;; own marks: text-engine/find-marks.rkt, spell-engine.rkt). Spell check skips web addresses, code
;; and link targets there: this Language's `spell-mask` local (md-spell-mask.rkt) gives spell-engine.rkt the mask.
;; The [[ note picker (library/wiki-ui.rkt) reads 'text-changed on the engine.

;; The document, saving, a backup restored and leaving the Language are plain text's in the engine
;; (lang-plain-text.rkt), with the kind 'markdown.
;;
;; Markdown's editing commands (Enter and Tab in lists and tables, the Format menu and toolbar,
;; Promote/Demote and Move Section) read and edit the note through rackmac/api, so they run here as
;; in text% (G3): this Language binds its markdown-key-pairs (below; they moved here from the core's modes.rkt,
;; hardening item 11), and names `link-at`.
(require racket/class "../../mode.rkt" "../../lang-plain-text.rkt" "../../keymap.rkt"
         (only-in "../../document-kind.rkt" register-kind-view!)
         (only-in "md-doc.rkt" current-md-document)
         (only-in "md-spell-mask.rkt" markdown-spell-mask)  ; what spell check skips: code, link targets, ...
         (only-in "md-format.rkt" md-inline-format)        ; Markdown's Bold, Italic, Strikethrough, Insert Link
         (only-in "../../inline-format.rkt")                     ; the core's commands that run `inline-format`
         (only-in "../../../rackmac-markdown/links.rkt" link-target-at)
         (only-in "md-structure.rkt")                      ; Markdown's structure provider, registered for markdown-mode
         (only-in "md-view.rkt" markdown-engine-view-open!)
         (only-in "../../buffer.rkt" set-engine-claimer!)
         (only-in "../../editor.rkt" register-tab-engine! all-buffers)
         (only-in "../../backup-restorers.rkt" register-backup-restorer!)
         (only-in "md-engine-inline.rkt" set-all-buffers!)
         ;; Markdown's engine parts, which document.rkt no longer loads (ENGINE-CUT 5): the Formatted styles,
         ;; the folds, editing where Formatted hides markup, and how its panes show the two views
         (only-in "md-engine-styles.rkt")
         (only-in "md-engine-folds.rkt")
         (only-in "md-engine-edit.rkt")
         (only-in "md-engine-view.rkt")
         (only-in "../../smoke-registry.rkt" register-smoke-check!)
         (only-in "../../../rackmac-markdown/main.rkt" parse-document document-blocks style-runs)
         (only-in "../../text-engine/structure.rkt"))           ; the structure-provider registry md-structure.rkt fills
(provide markdown-mode-name)

(define markdown-mode-name 'markdown-mode)

;; Enter/Tab/Shift-Tab in a list (#337, md-lists.rkt), Enter/Tab/Shift-Tab in a pipe table (#343,
;; #414, md-tables.rkt), and Promote/Demote heading and Move Section Up/Down on a heading line
;; (#299, outline-structure.rkt), are bound ahead of the global keymap's plain "Enter"/"Tab"/
;; "Shift-Tab", "Outdent/Indent Lines" and "Move Line Up/Down" commands, by NAME: a keymap only
;; ever stores command symbols (keymap.rkt), so this module does not require md-lists.rkt,
;; md-tables.rkt or outline-structure.rkt (which would cycle back through editor.rkt -- see
;; md-view.rkt's note on why it avoids the same thing). md-tables.rkt's table-tab/table-shift-tab/
;; table-enter take "Tab"/"Shift-Tab"/"Enter" here instead of md-lists.rkt's own markdown-indent/
;; markdown-outdent/markdown-enter, and fall through BY NAME to those exactly when the caret is
;; not inside a pipe table, so list behavior is unchanged.
;; markdown-mode's keymap (lang-markdown-engine.rkt).
(define markdown-key-pairs
  (list (cons "Enter" 'table-enter)
        (cons "Tab" 'table-tab)
        (cons "Shift-Tab" 'table-shift-tab)
        (cons "Mod-[" 'promote-heading)
        (cons "Mod-]" 'demote-heading)
        (cons "Alt-Up" 'move-section-up)
        (cons "Alt-Down" 'move-section-down)))

;; The engine holds no editor (tools/layers.rkt): Markdown's inline field finds the tab of a view through the tabs,
;; handed over here (md-engine-inline.rkt's set-all-buffers!). Tests that load the engine alone keep no tabs.
(set-all-buffers! all-buffers)

;; Markdown's files are the engine's (buffer.rkt's claimers).
(define (claim path mode)
  (and (eq? mode 'markdown-mode) markdown-mode-name))
(set-engine-claimer! claim)

(register-engine-language! markdown-mode-name #:kind 'markdown #:entered markdown-engine-view-open!)

;; Each way a note's document is made then picks its view (md-view.rkt): the one it had, Source for a
;; long note, the one remembered for its file, else the setting.
(define (load! b bs) (engine-load! b bs #:kind 'markdown) (markdown-engine-view-open! b))
(define (restore! b text enc eol caret)
  (engine-restore! b text enc eol caret #:kind 'markdown)
  (markdown-engine-view-open! b))
(register-backup-restorer! markdown-mode-name restore!)
;; A Markdown tab the app makes (a review saved as a note, a backup with no file) opens where a
;; Markdown file opens (G2). editor.rkt loads this module, and plain text's with it, before it makes
;; its first tab.
(define (new-tab! b text) (engine-new-tab! b text #:kind 'markdown) (markdown-engine-view-open! b))
(register-tab-engine! markdown-mode-name markdown-mode-name new-tab!)

;; The startup smoke's Markdown line (smoke.rkt runs the registered checks): the library is in the app and parses.
(define (check-markdown)
  (define ok? (with-handlers ([exn:fail? (lambda (e) #f)])
                (define d (parse-document "# Heading\n\nSome *text*.\n"))
                (and (= 2 (length (document-blocks d))) (pair? (style-runs d)))))
  (list (and ok? #t) (if ok? "rackmac-markdown parsed a note" "rackmac-markdown failed to parse")))
(register-smoke-check! "markdown" check-markdown)

(define-mode markdown-mode
  #:label "Markdown"
  #:kind 'markdown
  #:parent 'text-mode
  #:files '("*.md" "*.markdown")
  #:keymap (make-keymap/pairs 'markdown-mode markdown-key-pairs)
  ;; (document position) -> the link's target or #f, from the structure's parse (rackmac-markdown/links.rkt)
  #:locals `((link-at . ,(lambda (b pos) (link-target-at (current-md-document b) pos)))
             (spell-mask . ,markdown-spell-mask)
             (inline-format . ,md-inline-format))
  #:codec (text-codec load! engine-save)
  #:doc "Markdown: headings, emphasis, code, links, lists and quotes are formatted as you type.")
;; A note's view, for the menus (document-kind.rkt's active-view): formatted, or its Markdown source.
(register-kind-view! 'markdown (lambda (b) (send b local-ref 'markdown-view 'formatted)))
