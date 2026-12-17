#lang racket/base
;; Markdown notes in the new text engine, behind a preference (docs/TEXT-ENGINE-DESIGN.md §8, Phase 4,
;; F0): with `text-engine-markdown` on, a file that would open as Markdown opens in this Language
;; instead, whose codec reads the bytes into an engine state of kind 'markdown, shown in the engine's
;; view with its decorations drawn: headings in their sizes, the prose at the measure, a task's
;; checkbox that a click ticks, an image's preview below its line (text-engine/md-engine-*.rkt).
;;
;; A spike (F0), not Markdown on the engine: the Formatted view's other styles, folds by command,
;; links, the front-matter summary, Find, spell check and printing are F1 to F4 (PLAN-2026-12-13
;; §2.3, Wave F). The preference defaults to off whatever RACKMAC_TEXT_ENGINE says, so the sweep with
;; the engine on (tools/sweep.rkt --engine) still opens Markdown as today. With it off nothing here
;; is reached: no claimer answers, and Markdown opens in text% as before.
;;
;; The document, saving, a backup restored and leaving the Language are plain text's in the engine
;; (lang-plain-text.rkt), with the kind 'markdown.
;;
;; Markdown's editing commands (Enter and Tab in lists and tables, the Format menu and toolbar,
;; Promote/Demote and Move Section) read and edit the note through rackmac/api, so they run here as
;; in text% (G3): this Language binds the keys markdown-mode binds, and names the same `link-at`.
(require "mode.rkt" "settings.rkt" "lang-plain-text.rkt" "keymap.rkt"
         (only-in "md-doc.rkt" current-md-document)
         (only-in "md-links.rkt" link-target-at)
         (only-in "buffer.rkt" set-engine-claimer!)
         (only-in "editor.rkt" register-tab-engine!)
         (only-in "recovery.rkt" register-backup-restorer!)
         (only-in "modes.rkt" markdown-key-pairs)         ; text-mode and markdown-mode are defined there
         (only-in "text-engine/structure.rkt" register-structure-provider! markdown-structure-provider))
(provide markdown-engine-mode-name)

(define markdown-engine-mode-name 'markdown-engine-mode)

(define-setting text-engine-markdown
  #:contract boolean? #:default #f #:category "Experimental"
  #:label "Open Markdown notes in the new text engine (preview)"
  #:doc "Opens Markdown notes in Rackmac's own text engine, with headings in their sizes, checkboxes you can click and image previews. A preview of work in progress: links, folding, Find, spell check and printing do not work there yet, and most of the Formatted view's styles are missing. Applies to notes opened after it is turned on.")

(define (claim path mode)
  (and (eq? mode 'markdown-mode) (setting-ref 'text-engine-markdown) markdown-engine-mode-name))
(set-engine-claimer! claim)

(register-engine-mode! markdown-engine-mode-name)
(register-structure-provider! markdown-engine-mode-name markdown-structure-provider)

(define (load! b bs) (engine-load! b bs #:kind 'markdown))
(define (restore! b text enc eol caret) (engine-restore! b text enc eol caret #:kind 'markdown))
(register-backup-restorer! markdown-engine-mode-name restore!
                           #:enabled? (lambda () (setting-ref 'text-engine-markdown)))
;; A Markdown tab the app makes (a review saved as a note, a backup with no file) opens where a
;; Markdown file opens: the claimer above decides both (the lead's decision of 2026-12-16, G2), so
;; these tabs move to the engine when Markdown does. editor.rkt loads this module, and plain text's
;; with it, before it makes its first tab.
(define (new-tab! b text) (engine-new-tab! b text #:kind 'markdown))
(register-tab-engine! markdown-engine-mode-name markdown-engine-mode-name new-tab!)

(define-mode markdown-engine-mode
  #:label "Markdown (new engine)"
  #:parent 'text-mode
  #:keymap (make-keymap/pairs 'markdown-engine-mode markdown-key-pairs)
  ;; (document position) -> the link's target or #f, from the structure's parse (md-links.rkt)
  #:locals `((link-at . ,(lambda (b pos) (link-target-at (current-md-document b) pos))))
  #:codec (codec load! engine-save)
  #:doc "Markdown notes in Rackmac's own text engine (a preview). Chosen for Markdown files when the setting text-engine-markdown is on.")
