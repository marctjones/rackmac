#lang racket/base
;; Highlight-all for the find bar (RM-109, E6.M1.S1): every match gets a
;; background wash while the query is non-empty; the active match (the buffer's current
;; selection) gets a stronger one; both clear when told to, and painting is never an edit.
;; The find bar itself: find-session-test.rkt (its state) and find-bar-rally-test.rkt (on Rally);
;; this file covers find-highlight.rkt directly. No window system.
(require "isolated-home.rkt")   ; first: before any ../rackmac module reads a setting
(require rackunit racket/class "../rackmac/ext/find/find-highlight.rkt")

;; ---- state: set / get / clear -----------------------------------------------------------

;; A stand-in for an engine document: what find-highlight.rkt needs of one (text-engine/document.rkt).
(define marked%
  (class object%
    (define marks '())
    (define/public (set-kind-marks! k rs) (when (eq? k 'match) (set! marks rs)))
    (define/public (kind-mark-ranges k) (if (eq? k 'match) marks '()))
    (super-new)))

(test-case "a fresh object has no highlights; one with no marks takes none"
  (define b (new marked%))
  (check-equal? (find-highlight-ranges b) '())
  (set-find-highlights! (new object%) (list (cons 0 3)))
  (check-equal? (find-highlight-ranges (new object%)) '())
  (check-equal? (find-highlight-ranges b) '()))

(test-case "set-find-highlights! replaces the ranges; clear-find-highlights! empties them"
  (define b (new marked%))
  (set-find-highlights! b (list (cons 0 3) (cons 4 7)))
  (check-equal? (find-highlight-ranges b) (list (cons 0 3) (cons 4 7)))
  (set-find-highlights! b (list (cons 10 12)))
  (check-equal? (find-highlight-ranges b) (list (cons 10 12)) "a later call replaces, not appends")
  (clear-find-highlights! b)
  (check-equal? (find-highlight-ranges b) '()))

(test-case "highlights are tracked per object; clearing one leaves another alone"
  (define a (new marked%)) (define b (new marked%))
  (set-find-highlights! a (list (cons 0 1)))
  (set-find-highlights! b (list (cons 2 3)))
  (clear-find-highlights! a)
  (check-equal? (find-highlight-ranges a) '())
  (check-equal? (find-highlight-ranges b) (list (cons 2 3))))

;; The washes on a real document: the engine paints them as marks, tests/text-engine-find-marks-test.rkt.
