#lang rackmac/part
;; Where a slide show goes (docs/SLIDES.md): from slide to slide, and to which displays. Nothing here has a window.
(provide show-step show-move show-displays clock-text)

;; to: 'next, 'previous, 'first or 'last. hidden?: whether the show leaves out the slide at a place. at: a place from 0, or 'end, where the last slide
;; is over. What there is nothing to go to for stays where it is.
(define (show-step at to #:count count #:hidden? hidden?)
  (define (after i) (for/first ([k (in-range i count)] #:unless (hidden? k)) k))
  (define (before i) (for/first ([k (in-range (sub1 i) -1 -1)] #:unless (hidden? k)) k))
  (case to
    [(next) (if (eq? at 'end) 'end (or (after (add1 at)) 'end))]
    [(previous) (or (before (if (eq? at 'end) count at)) at)]
    [(first) (or (after 0) at)]
    [(last) (or (before count) at)]
    [else at]))

;; The same with what comes one after the other on a slide. step: how much of it is there; steps: how much there is of a place. -> the place and the step. Back from a slide's
;; start leads to the end of the one before.
(define (show-move at step to #:count count #:hidden? hidden? #:steps steps)
  (define (whole i) (if (eq? i 'end) 0 (steps i)))
  (cond
    [(and (eq? to 'next) (< step (whole at))) (values at (add1 step))]
    [(and (eq? to 'previous) (not (eq? at 'end)) (positive? step)) (values at (sub1 step))]
    [else
     (define then (show-step at to #:count count #:hidden? hidden?))
     (values then (if (and (eq? to 'previous) (not (equal? then at))) (whole then) 0))]))

;; Of so many displays the places of the one for the slides and the one for the notes, or #f with one display. The first is the main one, which is most often the
;; computer's own, which the speaker looks at.
(define (show-displays count #:swapped? [swapped? #f])
  (cond [(= count 1) (values 0 #f)]
        [swapped? (values 0 1)]
        [else (values 1 0)]))

;; Of so many milliseconds.
(define (clock-text ms)
  (define all (inexact->exact (floor (/ (max 0 ms) 1000))))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (define-values (minutes seconds) (quotient/remainder all 60))
  (define-values (hours rest) (quotient/remainder minutes 60))
  (if (zero? hours) (format "~a:~a" rest (two seconds)) (format "~a:~a:~a" hours (two rest) (two seconds))))
