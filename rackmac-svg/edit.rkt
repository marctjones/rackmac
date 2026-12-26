#lang racket/base
;; Changes to a drawing in an SVG file (docs/SVG.md, "Changing one"). Pure. What is drawn is read as for showing it, and a change is made in the file's own bytes, only
;; where the thing stands that it is about; so whatever else is in the file stays as it was written, also what Rackmac does not know.
;;
;; A thing is named by its place: the numbers of the elements that lead to it from the root, from 0. A change keeps the places of the others, but for one taken out.
(require racket/contract/base "arrange.rkt" "changes.rkt" (only-in "drawing.rkt" bounds/c) "paste.rkt" "things.rkt")
(provide
 place/c
 (contract-out
  [things? (-> any/c boolean?)]
  [read-things (-> bytes? (or/c #f things?))]                                 ; #f for a file whose things cannot be changed. exn:fail:user as read-svg
  [things-places (-> things? (listof place/c))]                               ; of those that a person takes for one thing, from the back to the front
  ;; The one at a point of the drawing. within: what is chosen already; a click on that goes to the thing in it. reach: how near is near enough.
  [thing-at (->* (things? real? real?) (#:within (or/c #f place/c) #:reach (>=/c 0)) (or/c #f place/c))]
  [thing-box (-> things? place/c (or/c #f bounds/c))]
  [thing-ends (-> things? place/c (or/c #f (list/c point/c point/c)))]        ; of a line or an arrow, which has no box to take hold of
  [same-things? (-> things? things? boolean?)]                                ; whether each place is still that of the same thing, however it looks now
  [thing-kind (-> things? place/c (or/c #f string?))]                         ; its element's name, or "arrow"
  [thing-form? (-> things? place/c boolean?)]                                 ; whether it keeps its form when it is made larger
  [thing-movable? (-> things? place/c boolean?)]
  [thing-words (-> things? place/c (or/c #f string?))]                        ; those that can be changed: of a text in one piece
  [thing-holds-words? (-> things? place/c any/c)]                             ; a shape that has words in it, or can have them; things-with-words puts them there
  [thing-to-attach (-> things? place/c point/c point/c (or/c #f place/c))]    ; what this line would be attached to when one end of it is put there; and its other end
  [thing-color (-> things? place/c (or/c 'fill 'stroke) (or/c #f string?))]   ; as the file has it
  ;; how thick its line is, or how large its letters are, in the drawing's units; #f where it has none
  [thing-size (-> things? place/c (or/c 'stroke-width 'font-size) (or/c #f real?))]
  [things-with-size (-> things? place/c (or/c 'stroke-width 'font-size) (>/c 0) result/c)]
  [things-with-box (-> things? place/c sides/c sides/c result/c)]           ; from one box to another
  [things-with-ends (-> things? place/c point/c point/c result/c)]
  [things-with-color (-> things? place/c (or/c 'fill 'stroke) (or/c 'none string?) result/c)]     ; a color as #rrggbb
  [things-with-words (-> things? place/c string? result/c)]
  [things-without (-> things? place/c result/c)]
  ;; form: 'rectangle, 'rounded, 'oval, 'diamond, 'line, 'arrow, or (cons 'words string). It is on top of the others, in the middle, or beside what is there; with its place.
  [things-with-added (-> things? any/c (values result/c place/c))]
  ;; Several at once, each (list place from to): boxes, or the two ends of a line. What a line is attached to takes its end along.
  [things-with-moves (-> things? (listof (list/c place/c list? list?)) result/c)]
  [things-with-alignment (-> things? (listof place/c) (or/c 'left 'center 'right 'top 'middle 'bottom 'across 'down) result/c)]    ; one alone: in the drawing
  [things-without-all (-> things? (listof place/c) result/c)]
  ;; These give other places to things, and say those of the ones they were about.
  [things-with-order (-> things? (listof place/c) (or/c 'front 'back 'forward 'backward) (values result/c (listof place/c)))]
  [things-grouped (-> things? (listof place/c) (values result/c (listof place/c)))]
  [things-ungrouped (-> things? place/c (values result/c (listof place/c)))]
  [thing-group? (-> things? place/c any/c)]
  [things-connected (-> things? (listof place/c) (or/c 'arrow 'elbow 'line) (values result/c (listof place/c)))]      ; from each to the next
  ;; Those of another drawing, or of the same, put into this one.
  [things-with-pasted (-> things? things? (listof place/c) (values result/c (listof place/c)))]
  [things-alone (-> things? (listof place/c) result/c)]                       ; a drawing of only these, as large as they are
  [things-with-page-fitted (-> things? result/c)]
  [drawing-page (-> things? sides/c)]                                         ; the box of all of the drawing
  [things-bytes (-> things? bytes?)]
  [empty-drawing bytes?]
  ;; For Undo: what leads from one file to another, and that done, with what leads back.
  [bytes-difference (-> bytes? bytes? list?)]
  [bytes-with-difference (-> bytes? list? (values bytes? list?))]))
