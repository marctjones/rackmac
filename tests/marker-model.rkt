#lang racket/base
;; The rule a marker follows through an edit, as a model for tests (seam-test.rkt, text-engine-seam-test.rkt):
;; a position `pos` with a `side` ('before: stays at an insertion point; 'after: moves past the new text),
;; where the text from s to old-end is replaced by new-len characters. Pure. The engine carries markers
;; through its change sets; this is the oracle the random-edit tests check them against.
(provide marker-model-position)

(define (marker-model-position pos side s old-end new-len)
  (cond
    [(< pos s) pos]
    [(> pos old-end) (+ pos new-len (- s old-end))]
    [(and (= pos s) (or (eq? side 'before) (< s old-end))) s]   ; at the start: stays (a deletion keeps it too)
    [(= pos old-end) (+ s new-len)]                              ; at the end: after the new text
    [else s]))                                                  ; inside what was deleted
