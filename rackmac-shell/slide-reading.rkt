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
               (for/vector ([s (in-vector slides)]) (string-join (filter non-empty-string? (map frame-said (slide-frames s))) "\n"))
               (for/vector ([s (in-vector slides)]) (flow-text (slide-notes s)))
               missing (hash-ref (deck-meta d) 'pictures (hash))))

;; What a thing on a slide says to who does not see it. A picture that nobody described is told only when it is the slide's own, and no logo of its design.
(define (frame-said f)
  (define its (frame-attrs f))
  (define words (if (text-frame? f) (string-trim (flow-text (frame-content f))) ""))
  (define alt (string-trim (hash-ref its 'alt "")))
  (cond [(eq? (frame-kind f) 'image) (cond [(non-empty-string? alt) (string-append "Picture: " alt)] [(hash-ref its 'place #f) "Picture without a description"] [else ""])]
        [(eq? (frame-kind f) 'table) (string-append "Table: " words)]
        [(non-empty-string? words) words]
        [else alt]))
