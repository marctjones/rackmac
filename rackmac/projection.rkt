#lang racket/base
;; Lists that are not documents (docs/TEXT-FIRST-SURFACES-DESIGN.md §4). Track 0's
;; `text-projection<%>` (rackmac/document.rkt) gives Copy, Find and Open as Document a surface's
;; whole text and title; a list also has a selection, so `list-projection<%>` adds the selected
;; rows, Select All and Find. Kept here rather than in document.rkt so that file stays as Track 0
;; landed it. Panels (rackmac/ui/panel-view.rkt) implement it; so will the picker, the Library
;; lists and the outline (tfs-projection).
(require racket/class "document.rkt")
(provide text-projection<%> list-projection<%>)

(define list-projection<%>
  (interface (text-projection<%>)      ; projection-text, projection-title
    projection-selected-text           ; -> (or/c string #f): the selected rows, in projection-text's format
    projection-select-all!             ; -> void
    projection-find!))                 ; string (or/c 'forward 'backward) -> boolean: select the next match
