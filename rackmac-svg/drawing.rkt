#lang racket/base
;; What is drawn of an SVG file, as plain data from the back to the front, in units of the drawing with 0, 0 at its top left.
(require racket/contract/base "steps.rkt" "values.rkt")
(define stops/c (listof (cons/c (real-in 0 1) rgba/c)))
(define op? (lambda (v) (or (fill? v) (words? v) (photo? v) (group? v) (mixed? v) (filtered? v))))
;; paint: a colour, or a gradient whose place at x, y is
;;   linear  ax + by + c
;;   radial  that of the point where `back` takes x, y, between the focus and a circle about cx, cy
;; spread: what is beyond its ends: 'pad, 'repeat or 'reflect
(define bounds/c (list/c flonum? flonum? flonum? flonum?))
(provide
 stops/c bounds/c
 (contract-out
  [op? (-> any/c boolean?)]
  [struct linear ([a flonum?] [b flonum?] [c flonum?] [stops stops/c] [spread symbol?])]
  [struct radial ([back matrix/c] [cx flonum?] [cy flonum?] [r flonum?] [fx flonum?] [fy flonum?] [stops stops/c] [spread symbol?])]
  [struct fill ([paint (or/c rgba/c linear? radial?)] [steps steps/c])]                     ; with the nonzero rule
  ;; One line of words, its baseline at x, y, moved by the matrix. anchor: what of it is there. fit: how wide it should be at most, or #f.
  [struct words ([matrix matrix/c] [x flonum?] [y flonum?] [anchor (or/c 'start 'middle 'end)] [fit (or/c #f flonum?)] [pieces (listof piece?)])]
  [struct piece ([text string?] [families (listof string?)] [size flonum?] [weight exact-integer?] [slanted? boolean?] [underlined? boolean?] [color rgba/c]
                 [dx flonum?] [dy flonum?])]                                                ; how far from where the one before ended
  ;; A picture file's bytes in a box, moved by the matrix. fit: 'fill to stretch it, or (list across down whole?): its place there, each 0 to 1, and whether all of it shows.
  ;; crisp?: its pixels are to be seen as squares when it is made larger, as those of a chart's.
  [struct photo ([matrix matrix/c] [box bounds/c] [fit (or/c 'fill list?)] [bytes bytes?] [crisp? boolean?])]
  ;; Drawn as one. clip: left, top, right and bottom. cover: what lets it show, by how opaque that is, and with by-light? also by how light.
  [struct group ([opacity (real-in 0 1)] [clip (or/c #f bounds/c)] [cover (or/c #f list?)] [by-light? boolean?] [ops list?])]
  ;; Drawn as one, and mixed with what is behind it in the same list. mode: as CSS names it.
  [struct mixed ([mode symbol?] [ops list?])]
  ;; What effects make of the picture of ops, inside the box. effects: each (list name inputs words ...), done in this order. An input is the name of one before it,
  ;; 'source or 'alpha, its opacity alone. The last is what shows. linear?: whether light is added up, or the numbers of the colours are. usual: ops to draw when
  ;; it cannot be done. With lengths in units of the drawing:
  ;;   blur across down   offset dx dy   flood rgba   merge   composite mode k1 k2 k3 k4   blend mode   matrix (20 numbers)   transfer (4 vectors of 256 bytes)   grow across down more?
  [struct filtered ([effects (listof list?)] [box bounds/c] [linear? boolean?] [ops list?] [usual list?])]
  ;; missing: what is not drawn, or not as it should be, in words for the person.
  [struct drawing ([width (>/c 0)] [height (>/c 0)] [title (or/c #f string?)] [ops list?] [missing (listof string?)] [steps exact-nonnegative-integer?])]))

(struct linear (a b c stops spread) #:transparent)
(struct radial (back cx cy r fx fy stops spread) #:transparent)
(struct fill (paint steps) #:transparent)
(struct words (matrix x y anchor fit pieces) #:transparent)
(struct piece (text families size weight slanted? underlined? color dx dy) #:transparent)
(struct photo (matrix box fit bytes crisp?) #:transparent)
(struct mixed (mode ops) #:transparent)
(struct filtered (effects box linear? ops usual) #:transparent)
(struct group (opacity clip cover by-light? ops) #:transparent)
(struct drawing (width height title ops missing steps) #:transparent)
