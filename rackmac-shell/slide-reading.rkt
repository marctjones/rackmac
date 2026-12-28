#lang racket/base
;; What a reader of presentations gives (rackmac-pptx, rackmac-odf, rackmac-iwork, rackmac-old-office), with the words of each slide taken out of it: made where the file is read, on
;; another processor, and only looked at after that (docs/SLIDES.md).
(require racket/contract/base racket/string
         (only-in "../rackmac-flow/main.rkt" flow-loss-node flow-loss-detail flow-text) "../rackmac-slides/main.rkt")
(provide
 (contract-out
  ;; slides: a vector of them; texts, notes: their words. missing: a slide's id -> sentences for what does not show. pictures: name -> the bytes of a picture's file.
  [struct slides-read ([width real?] [height real?] [slides vector?] [texts vector?] [notes vector?] [missing hash?] [pictures hash?]) #:omit-constructor]
  [slides-view->read (-> slides-view? slides-read?)]))

(struct slides-read (width height slides texts notes missing pictures))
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
