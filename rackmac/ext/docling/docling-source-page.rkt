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
(require racket/class racket/draw racket/list racket/string net/base64
         (only-in "../../../rally/host/window.rkt" open-window window-closed?)
         (only-in "../../../rally/elements/image.rkt" canvas)
         (only-in "../../../rally/signal.rkt" signal signal-set!)
         (only-in "../../../rally/gfx.rkt" ->gfx gfx-set-smoothing! fill-rect! stroke-rect! draw-image! text-extent draw-text!)
         (only-in "../../theme.rkt" ui-font)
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

;; Paints `info` (or the reason there is none) on surface g (a Rally gfx, or a racket/draw dc a test
;; hands in), `w` by `h` pixels. Returns the rectangle the page took, (list x y width height), so tests
;; can find the box.
(define (draw-source-page! g0 w h info #:note [note #f])
  (define g (->gfx g0))
  (define margin 12)
  (define font (ui-font))
  (gfx-set-smoothing! g 'smoothed)
  (fill-rect! g (color-token 'line-highlight) 0 0 w h)
  (define (say text)
    (define-values (tw th td ta) (text-extent g text font))
    (draw-text! g text (max margin (/ (- w tw) 2)) (/ (- h th) 2) font (color-token 'text-2)))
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
     (fill-rect! g (make-object color% 255 255 255) x0 y0 sw sh)
     (stroke-rect! g (color-token 'stroke) 1 x0 y0 sw sh)
     (cond
       [bm (draw-image! g bm x0 y0 #:size (cons sw sh))]
       [else
        (draw-text! g (format "Page ~a (no page picture in this document)" (page-info-page info)) (+ x0 8) (+ y0 6)
                    font (color-token 'text-disabled))])
     (define accent (color-token 'accent))
     (define tint (make-object color% (send accent red) (send accent green) (send accent blue) 0.18))
     (for ([bx (in-list (page-info-boxes info))])
       (define bx0 (+ x0 (* scale (vector-ref bx 0))))
       (define by0 (+ y0 (* scale (vector-ref bx 1))))
       (define bw (* scale (- (vector-ref bx 2) (vector-ref bx 0))))
       (define bh (* scale (- (vector-ref bx 3) (vector-ref bx 1))))
       (fill-rect! g tint bx0 by0 bw bh)
       (stroke-rect! g accent 2 bx0 by0 bw bh))
     (list x0 y0 sw sh)]))

;; ---- the window -------------------------------------------------------------------------------------
;; A Rally window of its own, its canvas drawing through draw-source-page!. Each
;; refresh gives the canvas a new drawing, which repaints it.

(define source-window #f)
(define drawing (signal (lambda (g w h look) (void))))

(define (current-docling-buffer)
  (define b (current-buffer))
  (and b (docling-document-of b) b))

(define (refresh!)
  (when (source-page-open?)
    (define b (current-docling-buffer))
    (define info (and b (source-page-info-at b)))
    (define note (cond [(not b) "Open a Docling document."]
                       [(not info) "This paragraph has no position on a page."]
                       [else #f]))
    (signal-set! drawing (lambda (g w h look) (draw-source-page! g w h info #:note note)))))

(define (source-page-open?) (and source-window (not (window-closed? source-window))))

;; Shows (or brings forward) the source page window for the document in front.
(define (show-source-page!)
  (unless (source-page-open?)
    (set! source-window (open-window (canvas drawing) #:title "Source Page" #:width 520 #:height 700)))
  (refresh!))
(add-hook! 'status-changed (lambda _ (refresh!)))
