#lang racket/base
;; The Format toolbar group for notes (#336, docs/UI-DESIGN.md §2.3): Bold, Italic, Link, a
;; Heading popup (Heading 1-3, Body Text), Bulleted, Numbered, Checklist, an
;; Export popup (Export to Word…, Export as PDF…; UI-DESIGN §2.4's toolbar row) and the
;; Formatted/Markdown Source toggle at the end. Shown only for Markdown documents, the same
;; #:mode scoping the toolbar already uses to show Run only for Racket (toolbar.rkt). The formatting
;; buttons are #:edits?, so a read-only note shows only Export and the view toggle. The export
;; commands live in office.rkt and pdf-export.rkt; a popup item whose command is not loaded is
;; left out, and Export to Word dims without pandoc (its #:when).
(require "editor.rkt" "command.rkt" "toolbar.rkt" "md-view-commands.rkt" "md-format.rkt")

;; The Heading button's backing command (toolbar.rkt's `#:items`): never on a key or in the
;; Format menu, since Heading 1-3 and Body Text already are (md-format.rkt); it exists only so
;; the popup button has a title, a hover hint and a #:when to dim by. Run directly (the palette,
;; an alias) it just names the commands its popup groups.
(define-command (heading-menu)
  #:title "Heading" #:aliases ("heading menu" "heading styles" "apply heading")
  #:help "Choose a heading level or body text for the current paragraph."
  #:when markdown-text?
  (message "Format > Heading 1, Heading 2, Heading 3 or Body Text; or the toolbar's Heading button."))

;; The formatting buttons, Export and the view toggle, for a note in text% and in the text engine
;; alike: the commands read the note through rackmac/api (G3), PDF export draws an engine tab's own
;; state (G1), and the view toggle switches the engine's view field (md-view.rkt).
(for ([mode (in-list '(markdown-mode markdown-engine-mode))])
  (add-toolbar-item! 'toggle-bold #:group 'format #:mode mode #:edits? #t #:label "B")
  (add-toolbar-item! 'toggle-italic #:group 'format #:mode mode #:edits? #t #:label "I")
  (add-toolbar-item! 'insert-link #:group 'format #:mode mode #:edits? #t)
  (add-toolbar-item! 'heading-menu #:group 'format #:mode mode #:edits? #t
                     #:items '(heading-1 heading-2 heading-3 body-text) #:label "H▾")
  (add-toolbar-item! 'toggle-bulleted-list #:group 'format #:mode mode #:edits? #t #:label "•")
  (add-toolbar-item! 'toggle-numbered-list #:group 'format #:mode mode #:edits? #t #:label "1.")
  (add-toolbar-item! 'toggle-checklist #:group 'format #:mode mode #:edits? #t))
;; The Export button's backing command, as heading-menu is for the Heading button: the
;; commands it groups are in the File menu already.
(define-command (export-menu)
  #:title "Export" #:aliases ("export menu" "export options" "export note")
  #:help "Choose a format to export this note to: Word or PDF."
  #:when markdown-document?
  (message "File > Export to Word… or Export as PDF…; or the toolbar's Export button."))

(for ([mode (in-list '(markdown-mode markdown-engine-mode))])
  (add-toolbar-item! 'export-menu #:group 'format #:mode mode
                     #:items '(export-word export-pdf) #:label "⇪▾")
  (add-toolbar-item! 'toggle-markdown-view #:group 'format #:mode mode))
