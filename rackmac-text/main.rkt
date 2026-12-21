#lang racket/base
;; rackmac-text: the model of Rackmac's own text engine (docs/TEXT-ENGINE-DESIGN.md §4), pure and
;; with no GUI dependency. Layer 1, text storage (rope.rkt); layer 2, change sets (changes.rkt),
;; with markers, selections (markers.rkt) and the undo tree (history.rkt) mapped through them;
;; layer 3, text properties (properties.rkt) and decorations (decorations.rkt) on an interval tree
;; (rangeset.rkt); layer 4, editor states and transactions (state.rkt), and several selections as pure operations
;; on them (multi.rkt).
(require "rope.rkt" "changes.rkt" "markers.rkt" "history.rkt" "properties.rkt" "decorations.rkt" "state.rkt" "multi.rkt"
         (only-in "rangeset.rkt" ent ent? ent-from ent-to ent-value rangeset? empty-rangeset list->rangeset sorted-list->rangeset rangeset->list
                  rangeset-map rangeset-overlapping rangeset-remove-starting rangeset-insert rangeset-at))
(provide (all-from-out "rope.rkt" "changes.rkt" "markers.rkt" "history.rkt" "properties.rkt"
                       "decorations.rkt" "state.rkt" "multi.rkt")
         ;; the interval tree, for a client's own disjoint runs (the engine's text-style runs, #698)
         ent ent? ent-from ent-to ent-value rangeset? empty-rangeset list->rangeset sorted-list->rangeset rangeset->list
         rangeset-map rangeset-overlapping rangeset-remove-starting rangeset-insert rangeset-at)
