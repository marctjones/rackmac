#lang racket/base
;; What a reader of presentations gives (rackmac-pptx, rackmac-odf, rackmac-iwork, rackmac-old-office), with the words of each slide taken out of it: made where the file is read, on
;; another processor, and only looked at after that (docs/SLIDES.md).
(require racket/contract/base racket/string
         (only-in "../rackmac-flow/main.rkt" flow-loss-node flow-loss-detail flow-text) "../rackmac-slides/main.rkt" "slides-read.rkt")
(provide
 (contract-out
  [slides-view->read (-> slides-view? slides-read?)]))

(define (slides-view->read v)
  (define d (slides-view-deck v))
  (define slides (vector->immutable-vector (list->vector (deck-slides d))))
  (define missing
    (for/fold ([all (hasheqv)]) ([l (in-list (reverse (slides-view-losses v)))]) (hash-update all (flow-loss-node l) (lambda (ls) (cons (flow-loss-detail l) ls)) '())))
  (slides-read (deck-width d) (deck-height d) slides
               (for/vector ([s (in-vector slides)])
                 (string-join (for*/list ([f (in-list (slide-frames s))] #:when (text-frame? f) [t (in-value (flow-text (frame-content f)))] #:unless (string=? t "")) t) "\n"))
               (for/vector ([s (in-vector slides)]) (flow-text (slide-notes s)))
               missing (hash-ref (deck-meta d) 'pictures (hash))))
