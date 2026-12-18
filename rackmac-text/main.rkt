#lang racket/base
;; rackmac-text: the model of Rackmac's own text engine (docs/TEXT-ENGINE-DESIGN.md §4), pure and
;; with no GUI dependency. Layer 1, text storage (rope.rkt); layer 2, change sets (changes.rkt),
;; with markers, selections (markers.rkt) and the undo tree (history.rkt) mapped through them;
;; layer 3, text properties (properties.rkt) and decorations (decorations.rkt) on an interval tree
;; (rangeset.rkt); layer 4, editor states and transactions (state.rkt), and several selections as pure operations
;; on them (multi.rkt).
(require "rope.rkt" "changes.rkt" "markers.rkt" "history.rkt" "properties.rkt" "decorations.rkt" "state.rkt" "multi.rkt")
(provide (all-from-out "rope.rkt" "changes.rkt" "markers.rkt" "history.rkt" "properties.rkt"
                       "decorations.rkt" "state.rkt" "multi.rkt"))
