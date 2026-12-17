#lang racket/base
;; Show Markdown Source / Show Formatted (#269, docs/UI-DESIGN.md §2.2.1): the one command every
;; entry point runs (View menu, ⌥⌘U, the status segment in status-defaults.rkt, and the Format
;; group's last button once it exists), so they never disagree. The views themselves are in
;; md-view.rkt; this module adds the command and the hooks that need the open documents.
(require racket/class "command.rkt" "editor.rkt" "hook.rkt" "md-view.rkt" "document-kind.rkt")
(provide markdown-document? markdown-editable? markdown-text? markdown-text-editable?)

;; markdown-document? is the mode alone, on either editor (hooks ask it of buffers that are not
;; showing; md-view.rkt's set-markdown-view! switches text% or the engine); the menus ask
;; markdown-note? (a note is on screen) and markdown-editable? (and can be changed): document-kind.rkt.
;; These three are the text% note's: its two views, its folds and its snips.
(define (markdown-document? [b (current-buffer)]) (and (memq (send b get-mode) '(markdown-mode markdown-engine-mode)) #t))
(define (markdown-editable?) (and (markdown-note?) (editable-document?)))

;; markdown-text? is a note on either engine: Markdown in text%, or lang-markdown-engine.rkt's
;; Language, named here so this module need not load it. The editing commands that read the note
;; through rackmac/api's seam and structure (md-doc.rkt; G3) ask these, and work on both.
(define markdown-text-modes '(markdown-mode markdown-engine-mode))
(define (markdown-text? [b (current-buffer)]) (and (memq (send b get-mode) markdown-text-modes) #t))
(define (markdown-text-editable?) (and (document-open?) (markdown-text?) (editable-document?)))

(define-command (toggle-markdown-view)
  #:title "Show Markdown Source" #:menu "View" #:menu-order 22
  #:icon "keyboard" #:checked-title "Show Formatted" #:checked-icon "book"
  #:aliases ("view source" "markdown source" "raw markdown" "formatted view" "show formatted")
  #:help "Switch this note between its formatted view and its Markdown source."
  #:keys/mac ("Mod-Alt-u")
  #:when markdown-note?
  #:checked (lambda () (and (markdown-document?) (eq? (markdown-view (current-buffer)) 'source)))
  (define b (current-buffer))
  (when (markdown-document? b)
    (set-markdown-view! b (if (eq? (markdown-view b) 'source) 'formatted 'source))))

;; A long note opened in Source (md-view.rkt) says why, after open-file!'s own large-file note.
(define (explain-long-note b)
  (when (and (markdown-document? b) (markdown-long-note? b) (eq? (markdown-view b) 'source))
    (message "~a is a long note, so it opens as Markdown source. View > Show Markdown Source switches it to the formatted view."
             (send b get-name))))
(add-hook! 'after-open-file explain-long-note)

;; Saving a note records its view with its recents entry; a note first saved while untitled
;; keeps the view it was written in. Runs after recents.rkt's own save hook made the entry.
(define (remember-on-save b) (when (markdown-document? b) (remember-markdown-view! b)))
(add-hook! 'after-save remember-on-save #:priority -1)
