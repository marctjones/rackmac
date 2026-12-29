#lang racket/base
;; The slides of a presentation as the pages of a PDF or for a printer (docs/SLIDES.md): a page as large as the slide for each, without those that are hidden. Words and shapes are
;; drawn as such, so they are sharp at any size, and words can be found and copied in the PDF.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon) (only-in "../rally/rally/draw.rkt" picture-size) (only-in "../rally/rally/print.rkt" print-page print-page?)
         "../rackmac-slides/main.rkt" "elsewhere.rkt" "shown-picture.rkt" "slide-paint.rkt" "slide-reading.rkt")
(provide
 (contract-out
  ;; Gives what stops it: then neither is called. done and failed are called on the window's thread.
  [slides-on-paper (-> slides-read? (-> (listof print-page?) any) (-> exn:fail? any) (-> any))]))

(define most-wide 2048)
(define (slides-on-paper r done failed)
  (define going? #t)
  (define (on-window proc v) (call-soon (lambda () (when going? (set! going? #f) (proc v)))))
  (define slides (for/list ([s (in-vector (slides-read-slides r))] #:unless (hash-ref (slide-attrs s) 'hidden? #f)) s))
  (define names (remove-duplicates (append-map slide-picture-names slides)))
  (define (decoded name)
    (define bytes (hash-ref (slides-read-pictures r) name #f))
    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a picture on a slide: ~a" (exn-message e)) #f)])
      (and bytes
           (let ([all (vector->list (shown-picture-levels (with-levels (read-shown bytes))))])
             (or (findf (lambda (p) (let-values ([(w h) (picture-size p)]) (<= (max w h) most-wide))) all) (last all))))))
  (void (thread (lambda ()
                  (with-handlers ([exn:fail? (lambda (e) (on-window failed e))])
                    (when (null? slides) (error "It has no slides to show."))
                    (define pictures (elsewhere 'read-pictures #:parallel? #f (lambda () (for/hash ([name (in-list names)] #:break (not going?)) (values name (decoded name))))))
                    (when (string? pictures) (error pictures))
                    (define-values (w h) (values (slides-read-width r) (slides-read-height r)))
                    (on-window done (for/list ([s (in-list slides)])
                                      (print-page w h (lambda (g) (paint-slide! g s w h #:picture-of (lambda (name _wide) (hash-ref pictures name #f)))))))))))
  (lambda () (set! going? #f)))
