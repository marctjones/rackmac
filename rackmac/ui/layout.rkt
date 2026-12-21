#lang racket/base
;; Layout metrics on a 4 px grid (the old UI design §1.4 (git history)). One place, so the
;; window, dialogs and later surfaces stay consistent.
(require "../platform.rkt")
(provide (all-defined-out))

(define grid 4)
(define editor-inset-x 16)          ; space between the window edge and the text
(define editor-inset-y 12)
(define row-border 0)               ; window rows sit flush
(define bar-border 8)               ; find row, InfoBar
(define bar-spacing 8)
(define dialog-border 16)
(define dialog-spacing 12)
;; The toolbar's sizes and gaps live in ui/toolbar-panel.rkt (docs/PRODUCT.md, "The toolbar").
(define status-bar-height (if (eq? (system-type 'os) 'macosx) 22 24))
(define prose-measure 80)           ; characters per line for prose Languages
(define prose-inset-y 48)           ; space above a note's first line (space-12): a page, not a pane

;; Shape and focus, from the design system's tokens (docs/PRODUCT.md, "Look"): square by
;; default, radius-sm on inputs, radius-md on buttons, nothing pill-shaped; a 2 px focus outline
;; on everything. Windows 11 rounds in-page controls at 4 px and macOS fields at about the same,
;; so the brand's radii serve both platforms.
(define radius-sm 3)                ; inputs (the Library filter row), inline code, letter tiles
(define radius-md 4)                ; buttons (the start screen's action boxes)
(define focus-width 2)              ; stroke-focus: the keyboard focus ring, lists and segments alike

;; Painted lists (the Library sidebar, the Outline, the start screen's Recent): one set of
;; metrics so the lists agree with each other and with the platform. Rows are text plus
;; `list-row-pad` above and below: about 24 px on macOS (its sidebars are dense) and 28 px on
;; Windows, whose lists and navigation panes sit taller. Insets are on the 4 px grid.
(define (list-row-pad) (if (windows?) 6 4))   ; above and below a row's text
(define list-pad 4)                 ; above the first row and below the last
(define list-inset 12)              ; space-3: text in a flat list, and section labels
(define list-indent 16)             ; per tree level (space-4)
(define list-chevron 16)            ; the disclosure chevron's box
(define list-chevron-left 8)        ; space-2: the chevron gutter at the sidebar's edge
(define list-chevron-gap 4)         ; between the chevron and its label
(define list-marker 2)              ; the accent marker on the selected row
(define filter-row-height 36)       ; the "Find a note" row
(define section-header-height 26)   ; "Recent", "Folders", "Outline"

;; The start screen (section 2.8): the column's width, the action boxes and Recent's rows.
(define start-column-max 520)
(define start-action-height 32)
(define start-action-gap 12)
(define start-row-height 28)
(define start-side 32)

;; The editor's horizontal inset that centers a `measure`-wide column of text in a view
;; `view-width` wide, never less than the normal inset. #f measure: the normal inset.
(define (centered-inset view-width measure)
  (if measure
      (max editor-inset-x (quotient (- view-width (inexact->exact (ceiling measure))) 2))
      editor-inset-x))

;; The same with `lead` pixels of the measure kept left of the column (a Docling page's label gutter):
;; the column after the lead is where it would be without it, the lead in the inset to its left.
(define (lead-inset view-width measure lead)
  (if (and measure (> lead 0))
      (max editor-inset-x (- (centered-inset view-width (- measure lead)) lead))
      (centered-inset view-width measure)))

;; The right-hand slot (rackmac/panels.rkt): 320 px, mirroring the Library on the left
;; (docs/ASSISTANT-DESIGN.md §1.1 sizes the assistant panel that will share it).
(define right-slot-width 320)
