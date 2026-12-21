#lang racket/base
;; Lists that are not documents (docs/TEXT-FIRST-SURFACES-DESIGN.md §4). Track 0's
;; `text-projection<%>` (rackmac/document.rkt) gives Copy, Find and Open as Document a surface's
;; whole text and title; a list also has a selection, so `list-projection<%>` adds the selected
;; rows, Select All and Find. Kept here rather than in document.rkt so that file stays as Track 0
;; landed it. Panels (rackmac/ui/panel-view.rkt) implement it; so will the picker, the Library
;; lists and the outline (tfs-projection).
(require racket/class "document.rkt" "hook.rkt")
(provide text-projection<%> list-projection<%> note-projection-focus! last-focused-projection
         focused-object set-focused-object-reader!)

(define list-projection<%>
  (interface (text-projection<%>)      ; projection-text, projection-title
    projection-selected-text           ; -> (or/c string #f): the selected rows, in projection-text's format
    projection-select-all!             ; -> void
    projection-find!))                 ; string (or/c 'forward 'backward) -> boolean: select the next match

;; The projection that last had the keyboard. Open as Document runs from the palette, which takes
;; the keyboard itself, so it acts on the list the person was in before. Held weakly: a closed
;; window's list is not kept alive by having been focused once.
(define last-focused (make-weak-box #f))
(define (note-projection-focus! p)
  (set! last-focused (make-weak-box p))
  (run-hook 'keyboard-focus-changed))     ; the toolbar re-asks Copy, Find and Save
(define (last-focused-projection) (weak-box-value last-focused #f))

;; The object with the keyboard in the frontmost window, or #f. The host installs the reader
;; (gui-host.rkt: racket/gui's focus object); with none, nothing has the keyboard.
(define focused-object-reader (lambda () #f))
(define (set-focused-object-reader! read) (set! focused-object-reader read))
(define (focused-object) (focused-object-reader))
