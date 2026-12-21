#lang racket/base
;; F5+F5b: layout.rkt gained line-layout (indent, hanging indent, alignment) and sized replace boxes.
;; Rows with neither feature must lay out exactly as before. This pins a Markdown note's row geometry
;; (every row's start, end, height, baseline and segment boxes), wrapped and unwrapped, against
;; tests/data/row-geometry-pin.rktd, which was written by the layout code before F5 (commit 1ec73b3), and
;; written again when Markdown's list and quote indents came (md-engine-styles.rkt, #575): only the rows of
;; list and quote lines moved (checked by running this with the indents' provider emptied: it passed). Written
;; again when Formatted came to hide all markup (md-engine-styles.rkt's hidden spans, 'hidden segs of no width,
;; bullets and numbers drawn in the margin): rows with markup moved, plain prose rows did not.
;; To write the file again (only when a layout change is meant to move rows):
;;   RACKMAC_PIN_WRITE=1 racket tests/text-engine-row-geometry-pin-test.rkt
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class  racket/runtime-path
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt"
         "../rackmac/text-engine/layout.rkt"
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")   ; Markdown's engine parts (document.rkt loads none)
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-transaction)
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../rally/rally-text/main.rkt")

(define-runtime-path pin-file "data/row-geometry-pin.rktd")

(define note
  (string-append
   "---\ntitle: Pin\n---\n"
   "# Heading one\n\nA paragraph with **bold**, *italic*, `code` and a [link](https://x.org). "
   "It goes on long enough to wrap at the narrow width, and then some more words so it wraps twice or more.\n\n"
   "## Heading two\n\n- one\n- two with a longer item that should wrap when the view is narrow enough to need it\n"
   "  - nested\n1. first\n2. second\n\n- [ ] open task\n- [x] done task\n\n"
   "> A quote that is also long enough to wrap in the narrow view, at least once.\n\n"
   "```racket\n(define (f x)\n  (+ x 1))\n```\n\n| a | b |\n|---|---|\n| 1 | 2 |\n\n"
   "Tab\there and trailing   \n\n---\n\nLast line."))

(define hidden #f)
(define font (engine-view-font))
(define (md-doc str)
  (define s0 (make-engine-state str #:kind 'markdown))
  (make-shared-doc (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider))))

(define (geometry w wrap?)
  (define v (new text-view-rally% [parent hidden] [doc (md-doc note)] [font font] [decorated? #t]
                 [wrap? wrap?] [fixed-size (cons w 2000)]))
  (for/list ([r (rows-from (send v current-layout) 0 400)])
    (list (row-start r) (row-next r) (row-hard? r) (row-h r) (row-text-h r) (row-base r)
          (row-above r) (row-lines r)
          (for/list ([s (row-segs r)]) (list (seg-kind s) (seg-from s) (seg-to s) (seg-x s) (seg-w s)))
          (for/list ([wd (row-widgets r)]) (if (vector? wd) (cdr (vector->list wd)) wd)))))

(define now
  (for*/list ([w '(700 320)] [wrap? '(#t #f)])
    (list w wrap? (geometry w wrap?))))

(cond
  [(getenv "RACKMAC_PIN_WRITE")
   (call-with-output-file pin-file (lambda (o) (write now o)) #:exists 'truncate)
   (printf "wrote ~a\n" pin-file)]
  [else
   (define pinned (call-with-input-file pin-file read))
   (for ([p pinned] [n now])
     (test-case (format "Markdown rows unchanged: width ~a, wrap ~a" (car p) (cadr p))
       (check-equal? (length (caddr n)) (length (caddr p)) "row count")
       (for ([pr (caddr p)] [nr (caddr n)] [i (in-naturals)])
         (check-equal? nr pr (format "row ~a" i)))))])
