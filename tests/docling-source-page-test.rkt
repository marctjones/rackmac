#lang racket/base
;; The source page (rackmac/docling-source-page.rkt, docs/DOCLING-MODE-DESIGN.md §8, dl-source-page): the
;; page and box of the paragraph the caret is in, read from `prov` and `pages`, and painted to scale on
;; the page's picture, or on its outline when the document has no picture.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit "docling-page-util.rkt" racket/file racket/class racket/list racket/string racket/draw racket/runtime-path net/base64
         "../rackmac/editor.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/command.rkt"
         "../rackmac/ext/docling/docling-source-page.rkt" "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/settings.rkt")

(define dir (make-temporary-file "rackmac-docling-source~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(setting-set! 'docling-show-furniture #t)        ; the page header is the first item these checks use
(define-runtime-path fixtures "data/docling")
(define (open name)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (delete-file p)
  (copy-file (build-path fixtures name) p)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (doc name) (string->jdoc (file->string (build-path fixtures name))))
(define pdf "2305.03393v1-pg9.json")

(test-case "the page, its size and the box of an item, from the page's top left"
  (define info (source-page-info (doc pdf) "#/texts/0"))
  (check-equal? (page-info-page info) 1)
  (check-equal? (page-info-size info) '(612.0 . 792.0))
  (check-false (page-info-image-uri info))
  ;; BOTTOMLEFT: t 698.34, b 689.96 on a page 792 high
  (define bx (car (page-info-boxes info)))
  (check-= (vector-ref bx 0) 194.48 0.001)
  (check-= (vector-ref bx 1) (- 792.0 698.34) 0.001)
  (check-= (vector-ref bx 2) 447.54 0.001)
  (check-= (vector-ref bx 3) (- 792.0 689.96) 0.001)
  (check-true (< (vector-ref bx 1) (vector-ref bx 3)) "top above bottom"))

(test-case "an item with no position has no source page"
  (check-false (source-page-info (doc "docx_comments.docx.json") "#/texts/1"))
  (check-false (source-page-info (doc pdf) "#/texts/9999")))

(test-case "the caret's paragraph is the item: a table, a paragraph, a new paragraph from a split"
  (define b (open pdf))
  (define (at str) (send (pg b) set-position (+ (caar (regexp-match-positions (regexp-quote str) (page-chars b))) 3)))
  (define text-0 (jref (docling-item (doc pdf) "#/texts/0") "text"))
  (at text-0)
  (check-equal? (page-info-boxes (source-page-info-at b)) (page-info-boxes (source-page-info (doc pdf) "#/texts/0")))
  (run-command 'docling-enter)                               ; a new paragraph: the box of the one it came from
  (define q (+ 1 (paragraph-start b (add1 (position-paragraph b (page-caret b))))))
  (send (pg b) set-position (page-caret b))
  (check-equal? (page-info-page (source-page-info-at b)) 1)
  (define c (open "docx_comments.docx.json"))
  (send (pg c) set-position 3)
  (check-false (source-page-info-at c)))

;; ---- painting ---------------------------------------------------------------------------------------

(define (render info #:w [w 400] #:h [h 520])
  (define bm (make-bitmap w h))
  (define dc (new bitmap-dc% [bitmap bm]))
  (define rect (draw-source-page! dc w h info))
  (values bm dc rect))
(define (pixel dc x y)
  (define c (make-object color%))
  (send dc get-pixel (inexact->exact (round x)) (inexact->exact (round y)) c)
  (list (send c red) (send c green) (send c blue)))

(test-case "the box is drawn on the page, to scale; without a picture the page is a blank outline"
  (define info (source-page-info (doc pdf) "#/texts/2"))
  (define-values (bm dc rect) (render info))
  (define-values (x0 y0 sw sh) (apply values rect))
  (check-= (/ sw sh) (/ 612 792) 0.01 "the page keeps its proportions")
  (define scale (/ sw 612))
  (define bx (car (page-info-boxes info)))
  (define left (+ x0 (* scale (vector-ref bx 0))))
  (define top (+ y0 (* scale (vector-ref bx 1))))
  (define inside (pixel dc (+ left 20) (+ top 20)))
  (define outside (pixel dc (+ x0 3) (+ y0 3)))
  (check-not-equal? inside outside "the box is tinted")
  (check-equal? outside '(255 255 255) "the rest of the page is white")
  (define edge (pixel dc left (+ top 20)))
  (check-true (< (car edge) 140) "the outline is the accent colour, darker than the page"))

(test-case "a page picture is drawn under the box"
  (define picture (make-bitmap 100 130))
  (let ([pdc (new bitmap-dc% [bitmap picture])])
    (send pdc set-brush "red" 'solid) (send pdc set-pen "red" 1 'solid)
    (send pdc draw-rectangle 0 0 100 130)
    (send pdc set-bitmap #f))
  (define out (open-output-bytes))
  (send picture save-file out 'png)
  (define uri (string-append "data:image/png;base64," (bytes->string/latin-1 (base64-encode (get-output-bytes out) #""))))
  (define info (struct-copy page-info (source-page-info (doc pdf) "#/texts/2") [image-uri uri]))
  (define-values (bm dc rect) (render info))
  (define-values (x0 y0 sw sh) (apply values rect))
  (check-equal? (pixel dc (+ x0 4) (+ y0 4)) '(255 0 0) "the picture fills the page")
  (check-equal? (pixel dc (/ 400 2) 3) (pixel dc 2 2) "outside the page is the background"))

(test-case "no info says why, and paints no page"
  (define-values (bm dc rect) (render #f))
  (check-false rect))
