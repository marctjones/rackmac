#lang racket/base
;; Rackmac's own controls (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome"): each a canvas% drawing
;; itself through the drawing layer (ui/gfx.rkt), placed in ordinary racket/gui panels, with hover,
;; pressed, disabled and focus states, light and dark, 1x and 2x, keyboard use and a Tab order of
;; Rackmac's own. The chrome's surfaces are built from these.
;;
;;   control.rkt      control%: the base; focus-order, set-focus-order!, move-focus!, Return, Escape
;;   look.rkt         the shared font, metrics, state (cstate) and parts
;;   simple.rkt       label-control%  button-control%  checkbox-control%  chooser-control%
;;   text-field.rkt   text-field-control%, on field-model.rkt (a rackmac-text editor state)
;;   list.rkt         list-control%  tabs-control%
;;   group.rkt        group-panel%: a titled group of rows (a layout panel, not a control)
;;   toolbar-button.rkt  toolbar-button-control%: the toolbar's icon button, no focus
;;   bar.rkt          icon-button-control%  bar-label-control%: for the rows beside the document
(require "control.rkt" "look.rkt" "simple.rkt" "text-field.rkt" "field-model.rkt" "list.rkt" "group.rkt" "bar.rkt" "toolbar-button.rkt")
(provide (all-from-out "control.rkt" "look.rkt" "simple.rkt" "text-field.rkt" "field-model.rkt"
                       "list.rkt" "group.rkt" "bar.rkt" "toolbar-button.rkt"))
