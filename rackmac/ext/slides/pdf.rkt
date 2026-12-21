#lang racket/base
;; Export Slides as PDF (rackmac#740): one page per slide, the page the deck's size, every slide
;; drawn by render.rkt's draw-slide! as the viewer draws it, at its last build step. racket/draw's
;; pdf-dc% is the surface; it is handed to rally/gfx.rkt at once, so nothing here draws on a dc.
(require racket/contract/base racket/class racket/list
         (only-in racket/draw pdf-dc%)
         "../../../rally/gfx.rkt"
         "../../../rackmac-slides/main.rkt"
         "render.rkt")

(provide
 (contract-out
  [write-deck-pdf (->* (deck? path-string?) (#:image (-> any/c (or/c #f any/c)) #:builds? boolean?)
                       exact-nonnegative-integer?)]))

;; builds?: one page per build step (handouts that follow a talk), else one per slide. Returns the
;; number of pages written.
(define (write-deck-pdf d out #:image [image-of (lambda (_) #f)] #:builds? [builds? #f])
  (define dc (new pdf-dc% [interactive #f] [use-paper-bbox #f] [as-eps #f]
                  [width (deck-width d)] [height (deck-height d)] [output out]))
  (define g (->gfx dc))
  (send dc start-doc "slides")
  (define pages
    (for/sum ([s (in-list (deck-slides d))] [i (in-naturals 1)])
      (for/sum ([k (in-list (if builds? (range (add1 (slide-steps s))) (list #f)))])
        (send dc start-page)
        (draw-slide! g d s #:number i #:step k #:image image-of)
        (send dc end-page)
        1)))
  (send dc end-doc)
  pages)

(module+ test
  (require rackunit racket/file racket/port racket/system "../../../rackmac-mdslides/main.rkt")
  (define text "---\nslides: true\n---\n\n# One\n\nHello.\n\n# Two\n\n- a\n\n. . .\n\n- b\n")
  (define t (read-md-deck text))
  (define d (slides-view-deck (slides-lens-get md-slides-lens t)))
  ;; pdfinfo (poppler), where it is installed, counts the pages independently
  (define pdfinfo (find-executable-path "pdfinfo"))
  (define (pages-of file)
    (define out (with-output-to-string (lambda () (system* pdfinfo (path->string file)))))
    (string->number (cadr (regexp-match #px"Pages:\\s+([0-9]+)" out))))
  (define f (make-temporary-file "deck~a.pdf"))
  (check-equal? (write-deck-pdf d f) 2)
  (check-equal? (subbytes (file->bytes f) 0 5) #"%PDF-")
  (when pdfinfo (check-equal? (pages-of f) 2))
  (check-equal? (write-deck-pdf d f #:builds? #t) 3)
  (when pdfinfo (check-equal? (pages-of f) 3))
  (delete-file f))
