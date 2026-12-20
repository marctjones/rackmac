#lang racket/base
;; The source page (docs/DOCLING-MODE-DESIGN.md §6 and §8, dl-source-page): a document converted
;; from a PDF carries, in `pages`, the size of each page and sometimes its picture, and every item
;; carries `prov`, the page and box it came from. This window shows the page of the paragraph the
;; caret is in, with that item's box drawn on it, so a reader can check a paragraph against what the
;; converter saw. It is a window of its own because the panel API (rackmac/panel.rkt) has no image
;; view; it follows the caret and the document in front.
;;
;; A document with no page picture still shows the page's outline, to scale, with the box on it; one
;; whose item has no position (a Word file's) says so. Nothing here changes the document.
;;
;; `source-page-info` is the pure part (a document and an item's reference in, a page number, its
;; size, its picture and the boxes out); `draw-source-page!` paints one onto any dc, so both are
;; tested without a window.
(require racket/class racket/gui/base racket/list racket/string net/base64
         "model/json.rkt" "model/model.rkt" "model/sync.rkt" "docling-edit.rkt" "docling-view.rkt" "../../hook.rkt" "../../editor.rkt"
         (rename-in "../../ui/tokens.rkt" [token color-token]))
(provide (struct-out page-info) source-page-info source-page-info-at draw-source-page!
         show-source-page! source-page-open?)

;; page: the page number. size: (width . height) in points, or #f. image: the picture's bytes
;; thunk's result is read with read-bitmap, or #f. boxes: (vector left top right bottom) in points
;; from the page's top left, one for each place the item has on this page.
(struct page-info (page size image-uri boxes) #:transparent)

(define (num x) (let ([n (jnumber x)]) (and n (real? n) n)))

;; The box of one `prov` entry from the page's top left, or #f.
(define (prov-box prov page-h)
  (define bb (jref prov "bbox" #f))
  (define l (and (jobj? bb) (num (jref bb "l" #f))))
  (define t (and (jobj? bb) (num (jref bb "t" #f))))
  (define r (and (jobj? bb) (num (jref bb "r" #f))))
  (define b (and (jobj? bb) (num (jref bb "b" #f))))
  (and l t r b
       (let* ([bottom-left? (not (equal? (jref bb "coord_origin" "BOTTOMLEFT") "TOPLEFT"))]
              [y1 (if (and bottom-left? page-h) (- page-h t) t)]
              [y2 (if (and bottom-left? page-h) (- page-h b) b)])
         (vector (min l r) (min y1 y2) (max l r) (max y1 y2)))))

;; The page and boxes of the item at `ref`, or #f when it has no provenance. An inline group has none
;; of its own: its first run's item stands for it.
(define (source-page-info d ref #:run-ref [run-ref #f])
  (define it (or (docling-item d ref) (and run-ref (docling-item d run-ref))))
  (define provs (if it (jref it "prov" '()) '()))
  (define provs* (if (and (null? provs) run-ref (not (equal? run-ref ref)))
                     (let ([r (docling-item d run-ref)]) (if r (jref r "prov" '()) '()))
                     provs))
  (define first-prov (and (pair? provs*) (car provs*)))
  (define page-no (and first-prov (num (jref first-prov "page_no" #f))))
  (cond
    [(not page-no) #f]
    [else
     (define page (let ([pages (jref (jdoc-value d) "pages" #f)])
                    (and (jobj? pages) (jref pages (number->string page-no) #f))))
     (define w (and (jobj? page) (num (jref* page "size" "width"))))
     (define h (and (jobj? page) (num (jref* page "size" "height"))))
     (define uri (and (jobj? page) (let ([u (jref* page "image" "uri")]) (and (string? u) u))))
     (page-info page-no (and w h (cons w h)) uri
                (filter values
                        (for/list ([p (in-list provs*)] #:when (equal? (num (jref p "page_no" #f)) page-no))
                          (prov-box p h))))]))

;; The info for the paragraph the caret is in on the page of buffer `b`, or #f.
(define (source-page-info-at b)
  (define d (docling-document-of b))
  (define i (and d (let-values ([(s e) (page-selection b)]) (paragraph-info b (position-paragraph b s)))))
  (define blk (and i (hd-block i)))
  (and blk
       (let* ([ref (block-ref blk)]
              [pl (hd-place i)]
              [ref* (if (regexp-match? #rx"^#/" ref) ref (and pl (place-template pl)))]
              [run0 (hd-run0 i)])
         (and ref* (source-page-info d ref* #:run-ref (and run0 (run-ref run0)))))))

;; ---- painting ---------------------------------------------------------------------------------

(define (decode-image uri)
  (and uri
       (let ([m (regexp-match #rx"^data:image/[a-z+.-]+;base64," uri 0 (min 80 (string-length uri)))])
         (and m
              (with-handlers ([exn:fail? (lambda (e) #f)])
                (define bm (read-bitmap (open-input-bytes (base64-decode (string->bytes/latin-1 uri (char->integer #\?) (string-length (car m)))))))
                (and (send bm ok?) bm))))))

;; Paints `info` (or the reason there is none) on `dc`, `w` by `h` pixels. Returns the rectangle the
;; page took, (list x y width height), so tests can find the box.
(define (draw-source-page! dc w h info #:note [note #f])
  (define margin 12)
  (send dc set-smoothing 'smoothed)
  (send dc set-brush (color-token 'line-highlight) 'solid)
  (send dc set-pen (color-token 'line-highlight) 1 'transparent)
  (send dc draw-rectangle 0 0 w h)
  (define (say text)
    (send dc set-text-foreground (color-token 'text-2))
    (define-values (tw th td ta) (send dc get-text-extent text))
    (send dc draw-text text (max margin (/ (- w tw) 2)) (/ (- h th) 2)))
  (cond
    [(not info) (say (or note "Put the cursor in a paragraph that came from a page."))
                #f]
    [else
     (define size (page-info-size info))
     (define bm (decode-image (page-info-image-uri info)))
     (define pw (cond [size (car size)] [bm (send bm get-width)] [else 612]))
     (define ph (cond [size (cdr size)] [bm (send bm get-height)] [else 792]))
     (define scale (min (/ (- w (* 2 margin)) pw) (/ (- h (* 2 margin)) ph)))
     (define sw (* scale pw))
     (define sh (* scale ph))
     (define x0 (/ (- w sw) 2))
     (define y0 (/ (- h sh) 2))
     (send dc set-brush "white" 'solid)
     (send dc set-pen (color-token 'stroke) 1 'solid)
     (send dc draw-rectangle x0 y0 sw sh)
     (cond
       [bm (send dc draw-bitmap (let ([small (make-bitmap (max 1 (inexact->exact (round sw))) (max 1 (inexact->exact (round sh))))])
                                  (define sdc (new bitmap-dc% [bitmap small]))
                                  (send sdc set-smoothing 'smoothed)
                                  (send sdc set-scale (/ sw (send bm get-width)) (/ sh (send bm get-height)))
                                  (send sdc draw-bitmap bm 0 0)
                                  (send sdc set-bitmap #f)
                                  small)
                 x0 y0)]
       [else
        (send dc set-text-foreground (color-token 'text-disabled))
        (send dc draw-text (format "Page ~a (no page picture in this document)" (page-info-page info)) (+ x0 8) (+ y0 6))])
     (send dc set-pen (color-token 'accent) 2 'solid)
     (send dc set-brush (let ([c (make-object color% (send (color-token 'accent) red) (send (color-token 'accent) green) (send (color-token 'accent) blue) 0.18)]) c) 'solid)
     (for ([bx (in-list (page-info-boxes info))])
       (send dc draw-rectangle
             (+ x0 (* scale (vector-ref bx 0))) (+ y0 (* scale (vector-ref bx 1)))
             (* scale (- (vector-ref bx 2) (vector-ref bx 0))) (* scale (- (vector-ref bx 3) (vector-ref bx 1)))))
     (list x0 y0 sw sh)]))

;; ---- the window -------------------------------------------------------------------------------------

(define source-frame #f)
(define source-canvas #f)
(define last-info #f)
(define last-note #f)

(define (current-docling-buffer)
  (define b (current-buffer))
  (and b (docling-document-of b) b))

(define (refresh!)
  (when (and source-canvas source-frame (send source-frame is-shown?))
    (define b (current-docling-buffer))
    (set! last-info (and b (source-page-info-at b)))
    (set! last-note (cond [(not b) "Open a Docling document."]
                          [(not last-info) "This paragraph has no position on a page."]
                          [else #f]))
    (when b (send source-frame set-label (format "Source Page — ~a" (send b get-name))))
    (send source-canvas refresh)))

(define source-page-canvas%
  (class canvas%
    (super-new [style '(no-autoclear)])
    (define/override (on-paint)
      (define dc (send this get-dc))
      (define-values (w h) (send this get-client-size))
      (draw-source-page! dc w h last-info #:note last-note))))

(define (source-page-open?) (and source-frame (send source-frame is-shown?)))

;; Shows (or brings forward) the source page window for the document in front.
(define (show-source-page!)
  (unless source-frame
    (set! source-frame (new frame% [label "Source Page"] [width 520] [height 700]))
    (set! source-canvas (new source-page-canvas% [parent source-frame]))
    (add-hook! 'status-changed refresh!))
  (send source-frame show #t)
  (refresh!))
