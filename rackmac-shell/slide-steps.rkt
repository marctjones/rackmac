#lang racket/base
;; Where a slide show goes (docs/SLIDES.md): from slide to slide, and to which displays. Nothing here has a window.
(require racket/contract/base)
(define index/c exact-nonnegative-integer?)
(define at/c (or/c index/c 'end))
(provide
 at/c
 (contract-out
  ;; to: 'next, 'previous, 'first or 'last. hidden?: whether the show leaves out the slide at a place. at: a place from 0, or 'end, where the last slide
  ;; is over. What there is nothing to go to for stays where it is.
  [show-step (-> at/c symbol? #:count index/c #:hidden? (-> index/c any/c) at/c)]
  ;; The displays, by their places in Rally's list, whose first is the main one: the one for the slides, and the one for the notes, or #f with one display.
  [show-displays (->* (exact-positive-integer?) (#:swapped? boolean?) (values index/c (or/c #f index/c)))]
  [clock-text (-> real? string?)]))                                      ; of so many milliseconds

(define (show-step at to #:count count #:hidden? hidden?)
  (define (after i) (for/first ([k (in-range i count)] #:unless (hidden? k)) k))
  (define (before i) (for/first ([k (in-range (sub1 i) -1 -1)] #:unless (hidden? k)) k))
  (case to
    [(next) (if (eq? at 'end) 'end (or (after (add1 at)) 'end))]
    [(previous) (or (before (if (eq? at 'end) count at)) at)]
    [(first) (or (after 0) at)]
    [(last) (or (before count) at)]
    [else at]))

;; The main display is most often the computer's own, which the speaker looks at.
(define (show-displays count #:swapped? [swapped? #f])
  (cond [(= count 1) (values 0 #f)]
        [swapped? (values 0 1)]
        [else (values 1 0)]))

(define (clock-text ms)
  (define all (inexact->exact (floor (/ (max 0 ms) 1000))))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (define-values (minutes seconds) (quotient/remainder all 60))
  (define-values (hours rest) (quotient/remainder minutes 60))
  (if (zero? hours) (format "~a:~a" rest (two seconds)) (format "~a:~a:~a" hours (two rest) (two seconds))))
