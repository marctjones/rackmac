#lang racket/base
;; Markdown notes in the new text engine, behind a preference (docs/TEXT-ENGINE-DESIGN.md §8, Phase 4,
;; F0): with `text-engine-markdown` on, a file that would open as Markdown opens in this Language
;; instead, whose codec reads the bytes into an engine state of kind 'markdown, shown in the engine's
;; view with its decorations drawn: headings in their sizes, the prose at the measure, a task's
;; checkbox that a click ticks, an image's preview below its line (text-engine/md-engine-*.rkt).
;;
;; On by default since 2026-12-16, when F1 (styles), F2 (folds, front matter), F3 (checkboxes, image
;; previews, links) and G3 (editing commands) were merged: the owner's rule is to switch each kind of
;; file once it is usable and fix what turns up, with no text% compatibility (PLAN-2026-12-13
;; "Priority path"). RACKMAC_TEXT_ENGINE=0 turns the default off (tools/sweep.rkt --text%), as for
;; plain text. Find's highlights and spell check work as in plain text's engine tabs (the engine's
;; own marks: text-engine/find-marks.rkt, spell-engine.rkt). Spell check skips web addresses there
;; but not code or a link's file target: check-text-mask gets no Markdown document on the engine
;; (spell-engine.rkt), so the Markdown runs that spell.rkt's markdown-doc skips are checked. F4.
;; The [[ note picker (library/wiki-ui.rkt) reads 'text-changed on the engine, which does not run
;; 'text-edited.

;; The document, saving, a backup restored and leaving the Language are plain text's in the engine
;; (lang-plain-text.rkt), with the kind 'markdown.
;;
;; Markdown's editing commands (Enter and Tab in lists and tables, the Format menu and toolbar,
;; Promote/Demote and Move Section) read and edit the note through rackmac/api, so they run here as
;; in text% (G3): this Language binds the keys markdown-mode binds, and names the same `link-at`.
(require "mode.rkt" "settings.rkt" "lang-plain-text.rkt" "keymap.rkt"
         (only-in "md-doc.rkt" current-md-document)
         (only-in "md-links.rkt" link-target-at)
         (only-in "md-view.rkt" markdown-engine-view-open!)
         (only-in "buffer.rkt" set-engine-claimer!)
         (only-in "editor.rkt" register-tab-engine!)
         (only-in "recovery.rkt" register-backup-restorer!)
         (only-in "modes.rkt" markdown-key-pairs)         ; text-mode and markdown-mode are defined there
         (only-in "text-engine/structure.rkt" register-structure-provider! markdown-structure-provider))
(provide markdown-engine-mode-name)

(define markdown-engine-mode-name 'markdown-engine-mode)

(define-setting text-engine-markdown
  #:contract boolean? #:default (engine-default) #:category "Experimental"
  #:label "Open Markdown notes in the new text engine"
  #:doc "Opens Markdown notes in Rackmac's own text engine instead of the system's text view (on by default): the Formatted view's styles, folding, checkboxes you can click, image previews and links. Not there yet: spell check also checks code. Applies to notes opened after it is changed.")

(define (claim path mode)
  (and (eq? mode 'markdown-mode) (setting-ref 'text-engine-markdown) markdown-engine-mode-name))
(set-engine-claimer! claim)

(register-engine-mode! markdown-engine-mode-name)
;; A person's shortcuts and toolbar entries for markdown-mode, the Language their files knew
;; before the switch, apply to notes here too (mode.rkt).
(share-user-entries! markdown-engine-mode-name 'markdown-mode)
(register-structure-provider! markdown-engine-mode-name markdown-structure-provider)

;; Each way a note's document is made then picks its view (md-view.rkt): the one it had, Source for a
;; long note, the one remembered for its file, else the setting.
(define (load! b bs) (engine-load! b bs #:kind 'markdown) (markdown-engine-view-open! b))
(define (restore! b text enc eol caret)
  (engine-restore! b text enc eol caret #:kind 'markdown)
  (markdown-engine-view-open! b))
(register-backup-restorer! markdown-engine-mode-name restore!
                           #:enabled? (lambda () (setting-ref 'text-engine-markdown)))
;; A Markdown tab the app makes (a review saved as a note, a backup with no file) opens where a
;; Markdown file opens: the claimer above decides both (the lead's decision of 2026-12-16, G2), so
;; these tabs move to the engine when Markdown does. editor.rkt loads this module, and plain text's
;; with it, before it makes its first tab.
(define (new-tab! b text) (engine-new-tab! b text #:kind 'markdown) (markdown-engine-view-open! b))
(register-tab-engine! markdown-engine-mode-name markdown-engine-mode-name new-tab!)

(define-mode markdown-engine-mode
  #:label "Markdown"
  #:parent 'text-mode
  #:keymap (make-keymap/pairs 'markdown-engine-mode markdown-key-pairs)
  ;; (document position) -> the link's target or #f, from the structure's parse (md-links.rkt)
  #:locals `((link-at . ,(lambda (b pos) (link-target-at (current-md-document b) pos))))
  #:codec (codec load! engine-save)
  #:doc "Markdown notes in Rackmac's own text engine. Chosen for Markdown files while the setting text-engine-markdown is on (the default).")
