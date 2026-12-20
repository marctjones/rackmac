#lang racket/base
;; Open as Document, and finding the surface Copy, Select All and Find should act on
;; (docs/TEXT-FIRST-SURFACES-DESIGN.md §4). The lists that are not documents (the Library's,
;; the Outline, panels, the picker) implement list-projection<%>; `current-projection` is the one
;; with the keyboard, or the one that had it last (the palette takes the keyboard to run a
;; command). Routing Copy, Select All, Find and Save to it belongs in those commands, which are
;; in commands.rkt (Track 1, at rd-surface); this module gives them the pieces.
(require racket/class racket/gui/base
         "../../projection.rkt" "../../command.rkt" "../../editor.rkt" "../../context-menu.rkt"
         (only-in "../../buffer-api.rkt" replace-range! set-buffer-selection!))
(provide focused-text-projection current-projection open-as-document!)

;; The focused control when it is a text projection, else #f.
(define (focused-text-projection)
  (define w (get-top-level-focus-window))
  (define o (and w (send w get-focus-object)))
  (and o (is-a? o text-projection<%>) o))

(define (current-projection) (or (focused-text-projection) (last-focused-projection)))

;; A new untitled document holding p's text, named after p: an engine tab (G2), the text typed into
;; it, so it is unsaved and closing it asks.
(define (open-as-document! p)
  (define b (new-buffer! (send p projection-title)))
  (replace-range! 0 0 (send p projection-text) b)
  (set-buffer-selection! 0 0 b)
  (set-current-buffer! b)
  b)

(define-command (open-as-document)
  #:icon "new"
  #:aliases ("list as document" "copy list to a document" "export list" "save list")
  #:help "Open the list you are in as a new document you can save, print or export."
  #:title "Open as Document" #:menu #f
  #:when (lambda () (and (current-projection) #t))
  (open-as-document! (current-projection)))

;; In the Library's right-click menu too (its `library` group; the item acts on the list the
;; right-click was in, which a right-click focuses).
(add-context-item! 'open-as-document #:group 'library #:mode 'library)
