#lang racket/base
;; F1 (docs/TEXT-ENGINE-DESIGN.md §8, "F1 as built"): a keystroke in a Markdown note with a decorated view
;; attached, at three sizes (10 KB, 50 KB, 300 KB: prefixes of the 300 KB benchmark note), at the end and
;; mid-note: the dispatch with every field and the view's rebuild of the layout's inputs, then the frame
;; at 2x. Headless (a hidden frame, never focused). To rerun after F0b:
;;
;;   racket tools/text-view-spike/f1-sizes.rkt
(require "no-front-unless.rkt")
(require racket/class racket/gui/base racket/file racket/list racket/math racket/runtime-path racket/math
         "../../rackmac/text-engine/document.rkt" "../../rackmac/text-engine/view.rkt"
         "../../rackmac/text-engine/layout.rkt" "../../rackmac/text-engine/structure.rkt" (only-in "../../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../../rackmac-text/main.rkt")
(define-runtime-path fixture "../../rackmac-markdown/tests/fixtures/notes-300k.md")
(define full (file->string fixture))
(define hidden (new frame% [label "p"]))
(define (pct xs p) (list-ref (sort xs <) (min (sub1 (length xs)) (exact-floor (* p (length xs))))))
(define (measure kb)
  (define cut (let ([m (regexp-match-positions #rx"\n\n" full (* kb 1000))]) (if m (cdar m) (string-length full))))
  (define str (substring full 0 cut))
  (define s0 (let ([s (make-engine-state str #:kind 'markdown)]) (apply-transaction s (structure-provider-transaction s markdown-structure-provider))))
  (define d (make-shared-doc s0))
  (define v (new text-view% [parent hidden] [doc d] [font (engine-view-font)] [decorated? #t] [fixed-size (cons 1100 800)]))
  (send v render-frame 1100 800 2.0)
  (define marks (for/sum ([p (state-decorations s0)]) (decoration-set-count (cdr p))))
  (for/list ([where '(end mid)])
    (send v set-caret! (if (eq? where 'end) (sub1 (string-length str)) (quotient (string-length str) 2)))
    (send v show-caret!) (send v render-frame 1100 800 2.0)
    (define-values (ks fr)
      (for/fold ([ks '()] [fr '()]) ([i 60])
        (define a (current-inexact-milliseconds))
        (define s (shared-doc-state d))
        (doc-dispatch! d (make-transaction s #:changes (list (list (send v get-caret) (send v get-caret) "x")) #:selection (selection-cursor (add1 (send v get-caret)))))
        (send v current-layout) (send v show-caret!)
        (define b (current-inexact-milliseconds))
        (send v render-frame 1100 800 2.0)
        (values (cons (- b a) ks) (cons (- (current-inexact-milliseconds) b) fr))))
    (printf "~a KB (~a chars, ~a marks), ~a: keystroke p50 ~a p95 ~a ms; frame at 2x p50 ~a ms\n" kb cut marks where
            (real->decimal-string (pct (drop ks 10) 0.5) 2) (real->decimal-string (pct (drop ks 10) 0.95) 2) (real->decimal-string (pct fr 0.5) 2))))
(for ([kb '(10 50 300)]) (measure kb))
