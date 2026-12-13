#lang racket/base
;; One keystroke at the end of a file, in stages, without a window (docs/TEXT-ENGINE-DESIGN.md §8,
;; Phase 2): the transaction and the row index, bringing the caret into view, and the frame drawn
;; into an image; first with a fresh view, then after scrolling 240 pages (as bench.rkt does), so the
;; row index holds the lines passed. What it leaves out of bench.rkt's typing time is putting the
;; frame on the window.
;;
;;   racket tools/text-view-spike/key-profile.rkt FILE
(require "../../tests/no-front.rkt")
(require racket/class racket/gui/base racket/list
         "view.rkt"
         "../../rackmac-text/main.rkt")
(define path (vector-ref (current-command-line-arguments) 0))
(define (p50 xs) (/ (round (* 100 (list-ref (sort xs <) (quotient (length xs) 2)))) 100.0))
(define f (new frame% [label "p"]))
(for ([warm-rows '(0 240)])
  (define d (make-shared-doc (open-state path)))
  (define v (new text-view% [parent f] [doc d] [prose? #t] [fixed-size (cons 1100 800)]))
  (send v render-frame 1100 800 2.0)
  ;; as bench.rkt does: scroll a page a frame first, so the row index holds the lines passed
  (for ([i warm-rows]) (send v scroll-by! 760) (send v render-frame 1100 800 2.0))
  (define len (text-length (editor-state-text (shared-doc-state d))))
  (send v set-caret! len) (send v show-caret!) (send v render-frame 1100 800 2.0)
  (define-values (a b c)
    (for/lists (a b c) ([i 200])
      (collect-garbage 'minor)
      (define t0 (current-inexact-milliseconds))
      (send v insert-string! "x")
      (define t1 (current-inexact-milliseconds))
      (send v show-caret!)
      (define t2 (current-inexact-milliseconds))
      (send v render-frame 1100 800 2.0)
      (define t3 (current-inexact-milliseconds))
      (values (- t1 t0) (- t2 t1) (- t3 t2))))
  (printf "~a pages scrolled first: dispatch and map ~a ms; show-caret ~a ms; frame ~a ms (~a)\n"
          warm-rows (p50 a) (p50 b) (p50 c) (send v last-frame-kind)))
