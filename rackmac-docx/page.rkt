#lang racket/base
;; The page the document is laid out for: its width and its left and right margins, from the body's
;; last section (w:sectPr: w:pgSz w:w, w:pgMar w:left and w:right, in twentieths of a point), so a view
;; can show the text at the width Word wraps it and the paper around it. A document without those
;; values gets Word's defaults for a new document: Letter, 8.5 in wide, with 1 in margins.
;; Only the last section is read: a document whose sections differ in width is shown at the last one's.
(require "xml.rkt" "model.rkt")
(provide (struct-out page-geometry) docx-page-geometry default-page-geometry)

;; All in points. text-width = width - left - right.
(struct page-geometry (width left right text-width) #:transparent)

(define default-page-geometry (page-geometry 612.0 72.0 72.0 468.0))

(define (twips->points v default)
  (define n (and v (string->number v)))
  (if (and n (real? n) (>= n 0)) (/ (exact->inexact n) 20.0) default))

(define (docx-page-geometry d)
  (define sect
    (for/last ([b (in-list (docx-body d))] #:when (and (x? b) (eq? (x-name b) 'w:sectPr))) b))
  (define pg (and sect (x-kid sect 'w:pgSz)))
  (define mar (and sect (x-kid sect 'w:pgMar)))
  (define w (twips->points (and pg (x-attr pg 'w:w)) (page-geometry-width default-page-geometry)))
  (define l (twips->points (and mar (or (x-attr mar 'w:left) (x-attr mar 'w:start))) (page-geometry-left default-page-geometry)))
  (define r (twips->points (and mar (or (x-attr mar 'w:right) (x-attr mar 'w:end))) (page-geometry-right default-page-geometry)))
  ;; a page too narrow for its margins (a broken file) keeps the default text width
  (if (> (- w l r) 72.0)
      (page-geometry w l r (- w l r))
      default-page-geometry))
