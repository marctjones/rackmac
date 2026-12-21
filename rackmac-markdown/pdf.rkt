#lang racket/base
;; The PDF renderer (design §4.3, mdlib-pdf #402): layout.rkt's boxes, paginated and drawn on a
;; `pdf-dc%`. Pagination is a greedy fill of the page's content box with two rules: a heading
;; never ends a page -- it moves to the next page with the headings right after it and the
;; first row of what follows -- and nothing splits inside a row, so a code block breaks only
;; between its lines (a wrapped line is one row). A row taller than a page gets a page of its
;; own, and a heading whose group is taller than a page starts one (only then can it end a
;; page). Pages carry a page number in the bottom margin.
;;
;; `paginate` is pure (boxes in, pages out) so the rules are tested on its output; `draw-pages`
;; draws pages on any dc<%> (print preview could use it); `document->pdf` does both onto a file.
;; Fonts, colours and images come from the caller as in layout.rkt; the defaults here are plain
;; serif text, monospace code and bold headings. Raw HTML does not print. The app's Export as
;; PDF... (rackmac/pdf-export.rkt, #279) still prints the styled text% with print-to-dc; it
;; switches to this when the maintainer's side-by-side comparison favours it (#402).
(require racket/class racket/draw racket/list "ast.rkt" "layout.rkt")
(provide paginate (struct-out frag)
         draw-pages document->pdf default-pdf-font default-pdf-colors)

;; --- pagination -------------------------------------------------------------------------------

;; A box's rows that fall on one page: y is the first row's top in the page's content box.
(struct frag (box y rows) #:transparent)

(define (rows-height rows) (for/sum ([r (in-list rows)]) (lrow-height r)))

;; boxes -> pages, each a list of frags, for a content box `height` points tall.
(define (paginate boxes #:height height)
  (define pages '()) (define page '()) (define y 0.0) (define prev #f)
  (define (new-page!)
    (unless (null? page) (set! pages (cons (reverse page) pages)))
    (set! page '()) (set! y 0.0) (set! prev #f))
  (define (gap b) (if (or (null? page) (not prev)) 0.0 (max (lbox-space-after prev) (lbox-space-before b))))
  ;; The height a heading needs here: itself, the headings right after it, and the first row
  ;; of the box after those (with the gaps between).
  (define (keep-height bs)
    (let loop ([bs bs] [h 0.0] [p prev] [first? #t])
      (cond
        [(null? bs) h]
        [else
         (define b (car bs))
         (define g (if (and first? (null? page)) 0.0 (if p (max (lbox-space-after p) (lbox-space-before b)) 0.0)))
         (if (eq? (lbox-kind b) 'heading)
             (loop (cdr bs) (+ h g (rows-height (lbox-rows b))) b #f)
             (+ h g (if (pair? (lbox-rows b)) (lrow-height (car (lbox-rows b))) 0.0)))])))
  (let loop ([bs boxes])
    (unless (null? bs)
      (define b (car bs))
      (when (and (eq? (lbox-kind b) 'heading) (pair? page) (> (+ y (keep-height bs)) height))
        (new-page!))
      (set! y (+ y (gap b)))
      ;; rows one by one; a heading's rows stay together (it was kept above)
      (let rows ([rs (lbox-rows b)] [acc '()] [top y])
        (cond
          [(null? rs) (unless (null? acc) (set! page (cons (frag b top (reverse acc)) page)))]
          [(and (> (+ y (lrow-height (car rs))) height) (or (pair? acc) (pair? page)))
           (unless (null? acc) (set! page (cons (frag b top (reverse acc)) page)))
           (new-page!)
           (set! prev b) ; the box continues: no gap at the top of the page
           (rows rs '() 0.0)]
          [else
           (define top* (if (null? acc) y top))
           (set! y (+ y (lrow-height (car rs))))
           (rows (cdr rs) (cons (car rs) acc) top*)]))
      (set! prev b)
      (loop (cdr bs))))
  (new-page!)
  (reverse pages))

;; --- drawing ----------------------------------------------------------------------------------

(define (default-pdf-font base bold? italic?)
  (define size (case base [(heading-1) 22] [(heading-2) 18] [(heading-3) 15] [(heading-4) 13]
                 [(heading-5) 12] [(heading-6) 12] [(code) 10] [else 12]))
  (define heading? (memq base '(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6)))
  (make-font #:size size #:size-in-pixels? #t #:family (if (eq? base 'code) 'modern 'roman)
             #:weight (if (or bold? heading?) 'bold 'normal) #:style (if italic? 'italic 'normal)))

;; Colours by what they paint.
(define default-pdf-colors
  (hash 'text (make-color 28 28 28) 'link (make-color 30 90 170) 'code-background (make-color 244 244 241)
        'rule (make-color 200 200 196) 'quote-bar (make-color 210 210 205) 'marker (make-color 90 90 90)
        'footer (make-color 120 120 120) 'tag (make-color 30 90 170) 'date (make-color 120 80 20)))

;; Draws `pages` on `dc` (between start-doc and end-doc): one page each, the content box at
;; `margin` from every edge of a `page-width` x `page-height` page. `image-bitmap`: dest ->
;; bitmap% or #f (then a light frame stands in).
(define (draw-pages pages dc #:page-width page-w #:page-height page-h #:margin margin
                    #:colors [colors default-pdf-colors] #:image-bitmap [image-bitmap (lambda (dest) #f)]
                    #:page-numbers? [numbers? #t] #:footer-font [footer-font (make-font #:size 9 #:size-in-pixels? #t #:family 'roman)])
  (define (color k) (hash-ref colors k (lambda () (hash-ref default-pdf-colors k))))
  (define (pen k [w 1]) (send dc set-pen (color k) w 'solid))
  (for ([pg (in-list pages)] [n (in-naturals 1)])
    (send dc start-page)
    (send dc set-smoothing 'smoothed)
    (for ([f (in-list pg)])
      (define b (frag-box f))
      (define x0 (+ margin (lbox-x b)))
      (define top (+ margin (frag-y f)))
      (define h (rows-height (frag-rows f)))
      (when (eq? (lbox-kind b) 'code)
        (define pad (lbox-space-before b))
        (send dc set-pen (color 'code-background) 1 'transparent)
        (send dc set-brush (color 'code-background) 'solid)
        (send dc draw-rectangle x0 (- top pad) (lbox-width b) (+ h pad pad)))
      (for ([d (in-list (lbox-decorations b))] #:when (quote-bar? d))
        (pen 'quote-bar 2)
        (send dc draw-line (+ margin (quote-bar-x d)) top (+ margin (quote-bar-x d)) (+ top h)))
      (for/fold ([y top]) ([r (in-list (frag-rows f))])
        (for ([it (in-list (lrow-items r))])
          (cond
            [(glyph? it) (draw-glyph dc it (+ x0 (glyph-x it)) (+ y (glyph-y it)) color)]
            [(rule? it)
             (pen (if (eq? (rule-kind it) 'hr) 'rule 'rule) (if (eq? (rule-kind it) 'hr) 1 0.5))
             (send dc draw-line (+ x0 (rule-x0 it)) (+ y (rule-y0 it)) (+ x0 (rule-x1 it)) (+ y (rule-y1 it)))]
            [(checkbox? it) (draw-checkbox dc it (+ x0 (checkbox-x it)) (+ y (checkbox-y it)) color)]
            [(picture? it)
             (define bm (image-bitmap (picture-dest it)))
             (define px (+ x0 (picture-x it))) (define py (+ y (picture-y it)))
             (cond
               [bm (send dc draw-bitmap-section-smooth bm px py (picture-width it) (picture-height it)
                         0 0 (send bm get-width) (send bm get-height))]
               [else (pen 'rule) (send dc set-brush "white" 'transparent)
                     (send dc draw-rectangle px py (picture-width it) (picture-height it))])]))
        (+ y (lrow-height r))))
    (when numbers?
      (send dc set-font footer-font)
      (send dc set-text-foreground (color 'footer))
      (define label (number->string n))
      (define-values (tw th _d _a) (send dc get-text-extent label))
      (send dc draw-text label (/ (- page-w tw) 2) (- page-h (/ margin 2) (/ th 2))))
    (send dc end-page)))

(define (draw-glyph dc g x y color)
  (define roles (glyph-roles g))
  (define k (cond [(memq 'link roles) 'link] [(memq 'tag roles) 'tag] [(memq 'date roles) 'date]
                  [(memq 'marker roles) 'marker] [else 'text]))
  (send dc set-font (glyph-font g))
  (send dc set-text-foreground (color k))
  (send dc draw-text (glyph-text g) x y #t)
  (define base (+ y (glyph-ascent g)))
  (when (memq 'link roles)
    (send dc set-pen (color 'link) 0.5 'solid)
    (send dc draw-line x (+ base 1.5) (+ x (glyph-width g)) (+ base 1.5)))
  (when (memq 'strike roles)
    (send dc set-pen (color k) 0.75 'solid)
    (define sy (+ y (* 0.62 (glyph-ascent g))))
    (send dc draw-line x sy (+ x (glyph-width g)) sy)))

(define (draw-checkbox dc c x y color)
  (define s (checkbox-size c))
  (send dc set-pen (color 'marker) 0.75 'solid)
  (send dc set-brush "white" 'transparent)
  (send dc draw-rectangle x y s s)
  (case (checkbox-state c)
    [(done) (send dc draw-line (+ x (* 0.2 s)) (+ y (* 0.55 s)) (+ x (* 0.42 s)) (+ y (* 0.78 s)))
            (send dc draw-line (+ x (* 0.42 s)) (+ y (* 0.78 s)) (+ x (* 0.82 s)) (+ y (* 0.22 s)))]
    [(cancelled) (send dc draw-line (+ x (* 0.2 s)) (+ y (* 0.5 s)) (+ x (* 0.8 s)) (+ y (* 0.5 s)))]
    [(in-progress) (send dc draw-line (+ x (* 0.5 s)) (+ y (* 0.2 s)) (+ x (* 0.2 s)) (+ y (* 0.8 s)))]
    [else (void)]))

;; --- onto a file ------------------------------------------------------------------------------

;; Writes `doc` to the PDF file `out` on paper `page-w` x `page-h` points (default US Letter)
;; inside `margin` points (1 in); returns the number of pages. Text is measured on the PDF's
;; own dc, so lines break as they print.
(define (document->pdf doc out
                       #:paper [paper '(612 . 792)] #:margin [margin 72]
                       #:fonts [font-for default-pdf-font] #:colors [colors default-pdf-colors]
                       #:image-size [image-size (lambda (dest) #f)]
                       #:image-bitmap [image-bitmap (lambda (dest) #f)]
                       #:style [st default-layout-style] #:page-numbers? [numbers? #t])
  (define page-w (car paper)) (define page-h (cdr paper))
  (define ps (new ps-setup%))
  (send ps set-mode 'file)
  (send ps set-file out)
  (send ps set-orientation 'portrait)
  (send ps set-margin 0 0)
  (send ps set-translation 0 0)
  (send ps set-scaling 1 1)
  (parameterize ([current-ps-setup ps])
    (define dc (new pdf-dc% [interactive #f] [parent #f] [use-paper-bbox #f] [as-eps #f]
                    [width page-w] [height page-h] [output out]))
    (send dc start-doc "rackmac-markdown")
    (define boxes (layout-document doc dc #:width (- page-w (* 2 margin)) #:fonts font-for
                                   #:image-size image-size #:style st))
    (define pages (let ([ps (paginate boxes #:height (- page-h (* 2 margin)))]) (if (null? ps) (list '()) ps)))
    (draw-pages pages dc #:page-width page-w #:page-height page-h #:margin margin #:colors colors
                #:image-bitmap image-bitmap #:page-numbers? numbers?)
    (send dc end-doc)
    (length pages)))
