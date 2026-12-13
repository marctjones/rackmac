#lang racket/base
;; Paired (docs/TEXT-ENGINE-DESIGN.md §8, Phase 2): typing at the end of a file, in blocks of 50
;; keystrokes alternating between a view that puts only the changed rows on the canvas and one that
;; puts the whole frame there, so both see the same load. Shows one window (no-front, unless
;; `front` is given), driven by the view's methods.
;;
;;   racket tools/text-view-spike/blit-ab.rkt FILE [front]
(require "no-front-unless.rkt")
(require racket/class racket/gui/base racket/list racket/math
         "view.rkt"
         "../../rackmac-text/main.rkt")
(define path (vector-ref (current-command-line-arguments) 0))
(define (p50 xs) (/ (round (* 100 (list-ref (sort xs <) (quotient (length xs) 2)))) 100.0))
(define d (make-shared-doc (open-state path)))
(define f (new frame% [label "a/b"] [width 1100] [height 800] [x 40] [y 40]))
(define p (new vertical-panel% [parent f]))
(define views (for/list ([pb '(#t #f)]) (new text-view% [parent p] [doc d] [prose? #t] [partial-blit? pb])))
(send f show #t)
(define (settle) (let loop ([i 0]) (when (< i 30) (yield) (sleep 0.01) (loop (add1 i)))))
(settle)
(define times (make-hash))
(for ([round 6])
  (for ([v views] [name '(partial whole)])
    ;; only the view measured is shown, so the other's repaint is not in its time
    (for ([o views]) (send p change-children (lambda (_) (list v))))
    (settle)
    (send v set-caret! (text-length (editor-state-text (shared-doc-state d))))
    (send v show-caret!) (send v refresh-now)
    (for ([i 50])
      (define t0 (current-inexact-milliseconds))
      (send v handle-key! #\x)
      (send v refresh-now)
      (hash-update! times name (lambda (l) (cons (- (current-inexact-milliseconds) t0) l)) '())
      (sleep/yield 0.0167))))
(for ([name '(partial whole)])
  (define l (hash-ref times name))
  (printf "~a: p50 ~a ms, p95 ~a ms, n ~a\n" name (p50 l)
          (/ (round (* 100 (list-ref (sort l <) (exact-floor (* 0.95 (length l)))))) 100.0) (length l)))
(exit 0)
