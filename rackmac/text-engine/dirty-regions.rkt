#lang racket/base
;; The regions a background pass over the text reads: the whole lines that hold every dirty range
;; (ranges still to check or to recolor), merged, so no word or token is cut at a region's edge.
;; A generic helper for any state field that works through its text line by line on a worker
;; thread; it names no field, Language or setting. Pure: no GUI.
(require "../text-lib.rkt")
(provide dirty->regions)

;; Sorted, merged (touching ranges join) union of a list of (from . to).
(define (merge-ranges rs)
  (let loop ([xs (sort rs < #:key car)] [acc '()])
    (cond
      [(null? xs) (reverse acc)]
      [(and (pair? acc) (<= (car (car xs)) (cdr (car acc))))
       (loop (cdr xs) (cons (cons (car (car acc)) (max (cdr (car acc)) (cdr (car xs)))) (cdr acc)))]
      [else (loop (cdr xs) (cons (car xs) acc))])))

;; The whole lines (a line's start to its end, before its line break) that hold every dirty range,
;; merged, each range clamped to the text first.
(define (dirty->regions t dirty)
  (define len (text-length t))
  (merge-ranges
   (for/list ([d (in-list dirty)])
     (define a (max 0 (min len (car d))))
     (define b (max a (min len (cdr d))))
     (cons (text-line->offset t (text-offset->line t a)) (text-line-end t (text-offset->line t b))))))
