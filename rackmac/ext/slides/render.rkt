#lang racket/base
;; Drawing a slide (rackmac#740): one procedure that the viewer, the sorter's thumbnails, present
;; mode, the presenter view and PDF export all call, so a slide looks the same everywhere. It draws
;; through rally/gfx.rkt only (never a dc), at any scale: the deck is laid out in its own points
;; (rackmac-slides' place-frames), then every length and font size is multiplied by the scale.
;;
;; What it draws: the theme's background (or the slide's color or picture), each frame's flowing
;; text wrapped to the frame (headings, paragraphs, bullets and numbers by level, code, quotes, simple
;; tables, pictures), shrunk to fit when it would overflow, the deck's header and footer, and the page
;; number when the deck paginates. Builds: only the blocks whose step has come.
;;
;; GUI-free: racket/draw's fonts, colors and bitmaps are plain data here (gfx.rkt's values).
(require racket/list racket/match racket/string racket/math racket/contract/base
         (only-in racket/class send)
         (only-in racket/draw make-font make-color read-bitmap color%)
         (only-in racket/class is-a?)
         "../../../rally/gfx.rkt"
         "../../../rackmac-flow/main.rkt"
         "../../../rackmac-slides/main.rkt")

(provide
 (struct-out slide-theme)
 (contract-out
  [deck-slide-theme (-> deck? slide? slide-theme?)]
  [draw-slide! (->* (gfx? deck? slide?)
                    (#:x real? #:y real? #:scale (and/c real? positive?)
                     #:step (or/c #f exact-nonnegative-integer?)
                     #:number (or/c #f exact-positive-integer?)
                     #:image (-> any/c (or/c #f any/c)))
                    void?)]
  [image-loader (-> (or/c #f path-string?) (-> any/c (or/c #f any/c)))]
  [slide-overflows? (-> deck? slide? boolean?)]))

;; ---- themes ------------------------------------------------------------------------------------------

;; Colors are color% values or names; faces are font face names or racket/draw families' symbols.
(struct slide-theme (background foreground accent muted code-background heading-face body-face mono-face
                     centered?)
  #:transparent)

(define (hex->color s)
  (define m (regexp-match #px"^#([0-9a-fA-F]{6})$" s))
  (define m3 (regexp-match #px"^#([0-9a-fA-F]{3})$" s))
  (cond
    [m (define n (string->number (cadr m) 16))
       (make-color (arithmetic-shift n -16) (bitwise-and (arithmetic-shift n -8) 255) (bitwise-and n 255))]
    [m3 (define cs (for/list ([c (in-string (cadr m3))]) (* 17 (string->number (string c) 16))))
        (apply make-color cs)]
    [else #f]))

;; A CSS-ish color from the deck's source ("#336699", "#369", "white"), or #f.
(define (color-of v)
  (and (string? v)
       (let ([s (string-trim v)])
         (or (hex->color s)
             (and (regexp-match? #px"^[a-zA-Z ]+$" s) s)))))

(define light (slide-theme "white" (make-color 34 34 34) (make-color 3 102 214) (make-color 110 110 110)
                           (make-color 242 242 242) 'swiss 'swiss 'modern #f))
(define gaia (slide-theme (make-color 255 248 225) (make-color 69 90 100) (make-color 2 136 209)
                          (make-color 120 140 150) (make-color 238 228 200) 'swiss 'swiss 'modern #f))
(define dark (slide-theme (make-color 30 32 36) (make-color 236 236 236) (make-color 120 180 255)
                          (make-color 160 160 160) (make-color 52 55 60) 'swiss 'swiss 'modern #f))

;; The deck's theme, as the slide's class and colors change it: Marp's default, gaia and uncover, and
;; the classes lead (centred) and invert (dark on light swapped).
(define (deck-slide-theme d s)
  (define attrs (slide-attrs s))
  (define meta (deck-meta d))
  (define class (let ([c (hash-ref attrs 'class (hash-ref meta 'class ""))]) (if (string? c) c "")))
  (define (class? name) (regexp-match? (pregexp (string-append "\\b" name "\\b")) class))
  (define base
    (match (deck-theme d)
      ['gaia gaia]
      ['uncover (struct-copy slide-theme light [centered? #t])]
      [_ light]))
  (define inverted (if (class? "invert") (if (eq? base light) dark (struct-copy slide-theme dark [accent (slide-theme-accent base)])) base))
  (define bg (color-of (hash-ref attrs 'backgroundColor (hash-ref meta 'backgroundColor #f))))
  (define fg (color-of (hash-ref attrs 'color (hash-ref meta 'color #f))))
  (struct-copy slide-theme inverted
               [background (or bg (slide-theme-background inverted))]
               [foreground (or fg (slide-theme-foreground inverted))]
               [centered? (or (slide-theme-centered? inverted) (class? "lead"))]))

;; ---- fonts -------------------------------------------------------------------------------------------

;; Sizes in deck points for a 960-point-wide page; they scale with the page.
(define (role-size role kind)
  (case kind
    [(title) 40]
    [(subtitle) 26]
    [else (case role
            [(heading-1) 36] [(heading-2) 30] [(heading-3) 26] [(heading-4 heading-5 heading-6) 24]
            [(caption footnote) 16]
            [else 24])]))

(define font-cache (make-weak-hash))
(define (font-for face size #:bold? [bold? #f] #:italic? [italic? #f])
  (define px (max 1 (exact-round size)))
  (define key (list face px bold? italic?))
  (or (hash-ref font-cache key #f)
      (let ([f (if (symbol? face)
                   (make-font #:size px #:family face #:size-in-pixels? #t
                              #:weight (if bold? 'bold 'normal) #:style (if italic? 'italic 'normal))
                   (make-font #:size px #:face face #:family 'swiss #:size-in-pixels? #t
                              #:weight (if bold? 'bold 'normal) #:style (if italic? 'italic 'normal)))])
        (hash-set! font-cache key f)
        f)))

;; ---- laying out text ---------------------------------------------------------------------------------

;; A piece of a line: text in a font and color, at x (relative to the line), optionally underlined or
;; struck through.
(struct piece (text font color x underline? strike?) #:transparent)
;; A line of text: its pieces, height and ascent. Or a picture: an image to draw at w x h. Or a rule.
(struct line (pieces indent height ascent bullet) #:transparent)
(struct pic (image w h) #:transparent)
(struct gap (height) #:transparent)
(struct shade (lines pad) #:transparent)          ; code: lines on a tinted box
(struct grid (rows col-w row-h) #:transparent)     ; a table: rows of cells of lines

;; inlines -> words: (text marks), spaces kept as their own words so wrapping can drop them at a break
(define (words-of inlines)
  (append*
   (for/list ([i (in-list inlines)])
     (cond
       [(run? i)
        (for/list ([w (in-list (regexp-match* #px"\\s+|[^\\s]+" (run-text i)))])
          (cons w (run-marks i)))]
       [(and (atom? i) (eq? (atom-kind i) 'break)) (list (cons 'break (atom-marks i)))]
       [(atom? i) (list (cons (atom-text i) (atom-marks i)))]
       [else '()]))))

(define (style-font theme base-size marks heading? scale)
  (define code? (hash-ref marks 'code #f))
  (font-for (if code? (slide-theme-mono-face theme) (if heading? (slide-theme-heading-face theme) (slide-theme-body-face theme)))
            (* scale base-size (if code? 0.9 1))
            #:bold? (or heading? (and (hash-ref marks 'bold #f) #t))
            #:italic? (and (hash-ref marks 'italic #f) #t)))

(define (style-color theme marks)
  (if (or (hash-ref marks 'link #f) (hash-ref marks 'tag #f)) (slide-theme-accent theme) (slide-theme-foreground theme)))

;; Greedy wrap of inlines into lines no wider than width (device units).
(define (wrap-inlines g theme inlines base-size heading? width scale #:indent [indent 0] #:bullet [bullet #f])
  (define words (words-of inlines))
  (define line-h (* scale base-size 1.25))
  (define (finish pieces)
    (define fonts (map piece-font pieces))
    (define-values (h a)
      (for/fold ([h line-h] [a 0]) ([f (in-list (if (null? fonts) (list (style-font theme base-size no-marks heading? scale)) fonts))])
        (define-values (w fh d _) (text-extent g "Xg" f))
        (values (max h (* 1.2 fh)) (max a (- fh d)))))
    (line (reverse pieces) indent h a bullet))
  (let loop ([ws words] [x 0] [pieces '()] [lines '()] [first? #t])
    (define (new-line) (finish pieces))
    (cond
      [(null? ws) (reverse (cons (new-line) lines))]
      [else
       (match-define (cons w marks) (car ws))
       (cond
         [(eq? w 'break) (loop (cdr ws) 0 '() (cons (new-line) lines) #f)]
         [else
          (define f (style-font theme base-size marks heading? scale))
          (define space? (regexp-match? #px"^\\s+$" w))
          (define text (if space? " " w))
          (define ww (text-width g text f))
          (cond
            [(and space? (= x 0)) (loop (cdr ws) x pieces lines first?)]
            [(and (> (+ x ww) (- width indent)) (> x 0))
             (if space?
                 (loop (cdr ws) 0 '() (cons (new-line) lines) #f)
                 (loop ws 0 '() (cons (new-line) lines) #f))]
            [else
             (loop (cdr ws) (+ x ww)
                   (cons (piece text f (style-color theme marks) x (and (hash-ref marks 'link #f) #t)
                                (and (hash-ref marks 'strike #f) #t))
                         pieces)
                   lines first?)])])])))

(define (bullet-for it n)
  (match (item-kind it)
    ['ordered (format "~a." n)]
    [_ (case (modulo (item-level it) 3) [(0) "•"] [(1) "–"] [else "◦"])]))

;; The laid-out content of a frame's document: a list of line, pic, gap, shade and grid.
(define (layout-doc g theme doc kind width scale image-of)
  (define size-of (lambda (role) (role-size role kind)))
  (define body (size-of 'body))
  (define para-gap (* scale body 0.45))
  (define counters (make-hasheqv))   ; ordered list numbering by level
  (define (layout-block b width)
    (match b
      [(para _ _ role content)
       (hash-clear! counters)   ; a paragraph ends the lists above it
       (define heading? (or (memq kind '(title)) (and (heading-level role) #t)))
       (append (wrap-inlines g theme content (size-of role) heading? width scale)
               (list (gap para-gap)))]
      [(item _ _ role ikind level task content)
       ;; numbering runs on through a list; another kind of list at this level starts again
       (define prev (hash-ref counters level #f))
       (define n (if (and prev (eq? (car prev) ikind)) (add1 (cdr prev)) 1))
       (hash-set! counters level (cons ikind n))
       (for ([k (in-list (hash-keys counters))] #:when (> k level)) (hash-remove! counters k))
       (define indent (* scale body (+ 1.2 (* 1.2 level))))
       (append (wrap-inlines g theme content (size-of role) #f width scale #:indent indent
                             #:bullet (if (eq? task #f) (bullet-for b n) (if task "☑" "☐")))
               (list (gap (* 0.3 para-gap))))]
      [(code _ _ info content)
       (define f (font-for (slide-theme-mono-face theme) (* scale body 0.75)))
       (define-values (_w h _d _a) (text-extent g "Xg" f))
       (define source (string-append* (for/list ([i (in-list content)]) (if (run? i) (run-text i) (atom-text i)))))
       (list (shade (for/list ([l (in-list (string-split source "\n" #:trim? #f))])
                      (line (list (piece l f (slide-theme-foreground theme) 0 #f #f)) 0 (* 1.15 h) (- h _d) #f))
                    (* scale 10))
             (gap para-gap))]
      [(blockquote _ _ children)
       (for/list ([x (in-list (append-map (lambda (c) (layout-block c (- width (* scale 24)))) children))])
         (if (line? x) (struct-copy line x [indent (+ (line-indent x) (* scale 24))]) x))]
      [(table _ _ rows)
       (define ncols (for/fold ([m 1]) ([r (in-list rows)]) (max m (length (row-cells r)))))
       (define col-w (/ width ncols))
       (define cell-rows
         (for/list ([r (in-list rows)] [ri (in-naturals)])
           (for/list ([c (in-list (row-cells r))])
             (append-map (lambda (b)
                           (match b
                             [(para _ _ role content)
                              (wrap-inlines g theme content (* 0.8 body) (= ri 0) (- col-w (* scale 12)) scale)]
                             [_ '()]))
                         (cell-children c)))))
       (define row-h (for/list ([cr (in-list cell-rows)])
                       (+ (* scale 8) (for/fold ([m 0]) ([ls (in-list cr)]) (max m (for/sum ([l (in-list ls)]) (line-height l)))))))
       (list (grid cell-rows col-w row-h) (gap para-gap))]
      [(image _ _ ref alt _)
       (define img (image-of ref))
       (if img
           (let* ([iw (send img get-width)] [ih (send img get-height)]
                  [w (min width (* scale iw))] [h (* ih (/ w iw))])
             (list (pic img w h) (gap para-gap)))
           (wrap-inlines g theme (list (run (format "[~a]" (if (string=? alt "") "picture" alt)) (hasheq 'italic #t)))
                         body #f width scale))]
      [_ '()]))
  (define out (append-map (lambda (b) (layout-block b width)) (flow-doc-blocks doc)))
  ;; no trailing gap
  (let loop ([xs (reverse out)])
    (if (and (pair? xs) (gap? (car xs))) (loop (cdr xs)) (reverse xs))))

(define (item-height x)
  (match x
    [(line _ _ h _ _) h]
    [(pic _ _ h) h]
    [(gap h) h]
    [(shade ls pad) (+ (* 2 pad) (for/sum ([l (in-list ls)]) (line-height l)))]
    [(grid _ _ hs) (apply + hs)]))

(define (line-width g l)
  (for/fold ([m 0]) ([p (in-list (line-pieces l))]) (max m (+ (piece-x p) (text-width g (piece-text p) (piece-font p))))))

;; ---- drawing -----------------------------------------------------------------------------------------

(define (draw-line! g l x y centered? width)
  (define dx (if centered? (max 0 (/ (- width (line-width g l) (line-indent l)) 2)) 0))
  (define x0 (+ x (line-indent l) dx))
  (define base (+ y (line-ascent l) (/ (- (line-height l) (* 1.2 (line-ascent l))) 2)))
  (when (line-bullet l)
    (define p (and (pair? (line-pieces l)) (car (line-pieces l))))
    (define f (if p (piece-font p) (font-for 'swiss 12)))
    (define bw (text-width g (line-bullet l) f))
    (draw-text!/base g (line-bullet l) (- x0 bw (text-width g " " f)) base f (if p (piece-color p) "black")))
  (for ([p (in-list (line-pieces l))])
    (define px (+ x0 (piece-x p)))
    (draw-text!/base g (piece-text p) px base (piece-font p) (piece-color p))
    (when (or (piece-underline? p) (piece-strike? p))
      (define w (text-width g (piece-text p) (piece-font p)))
      (define-values (_w h d _a) (text-extent g "X" (piece-font p)))
      (define ly (if (piece-strike? p) (- base (* 0.3 (- h d))) (+ base 2)))
      (stroke-line! g (piece-color p) (max 1 (/ h 20)) px ly (+ px w) ly))))

;; draw-text! puts the text's top at y; this puts its baseline at base.
(define (draw-text!/base g s x base f color)
  (define-values (_w h d _a) (text-extent g s f))
  (draw-text! g s x (- base (- h d)) f color))

(define (draw-items! g theme items x y width centered?)
  (for/fold ([y y]) ([it (in-list items)])
    (match it
      [(? line? l) (draw-line! g l x y centered? width)]
      [(pic img w h) (draw-image! g img (if centered? (+ x (/ (- width w) 2)) x) y #:size (cons w h))]
      [(gap _) (void)]
      [(shade ls pad)
       (fill-rect! g (slide-theme-code-background theme) x y width (item-height it))
       (for/fold ([ly (+ y pad)]) ([l (in-list ls)])
         (draw-line! g l (+ x pad) ly #f (- width (* 2 pad)))
         (+ ly (line-height l)))]
      [(grid rows col-w row-hs)
       (for/fold ([ry y]) ([r (in-list rows)] [rh (in-list row-hs)] [ri (in-naturals)])
         (for ([c (in-list r)] [ci (in-naturals)])
           (for/fold ([ly (+ ry 4)]) ([l (in-list c)])
             (draw-line! g l (+ x (* ci col-w) 6) ly #f (- col-w 12))
             (+ ly (line-height l))))
         (stroke-line! g (slide-theme-muted theme) (if (= ri 0) 2 1) x (+ ry rh) (+ x (* col-w (length r))) (+ ry rh))
         (+ ry rh))])
    (+ y (item-height it))))

;; Lays out a frame, shrinking the text until it fits (down to half size).
(define (fit-frame g theme f doc r scale image-of)
  (define w (* scale (rect-w r)))
  (define h (* scale (rect-h r)))
  (let loop ([k 1.0])
    (define items (layout-doc g theme doc (frame-kind f) w (* scale k) image-of))
    (define total (for/sum ([x (in-list items)]) (item-height x)))
    (if (and (> total h) (> k 0.5))
        (loop (* k 0.9))
        (values items total (> total h)))))

(define (frame-doc-at f step)
  (if step (doc-at-step (frame-content f) step) (frame-content f)))

;; Reads pictures named in the deck, relative to dir; each is read once.
(define (image-loader dir)
  (define cache (make-hash))
  (lambda (ref)
    (and (string? ref)
         (not (regexp-match? #px"^[a-z]+://" ref))
         (hash-ref! cache ref
                    (lambda ()
                      (define p (if dir (build-path dir ref) (string->path ref)))
                      (and (file-exists? p)
                           (with-handlers ([exn:fail? (lambda (_) #f)]) (read-bitmap p))))))))

(define (no-images _) #f)

(define (draw-slide! g d s #:x [x 0] #:y [y 0] #:scale [scale 1] #:step [step #f] #:number [number #f]
                     #:image [image-of no-images])
  (define theme (deck-slide-theme d s))
  (define W (* scale (deck-width d)))
  (define H (* scale (deck-height d)))
  (call-with-clip g x y W H
    (lambda ()
      (fill-rect! g (slide-theme-background theme) x y W H)
      (define bg (let ([ref (hash-ref (slide-attrs s) 'background-image #f)]) (and ref (image-of ref))))
      (when bg
        ;; cover: fill the page, cropping the longer side
        (define iw (send bg get-width)) (define ih (send bg get-height))
        (define k (max (/ W iw) (/ H ih)))
        (define sw (/ W k)) (define sh (/ H k))
        (draw-image! g bg x y #:part (list (/ (- iw sw) 2) (/ (- ih sh) 2) sw sh) #:size (cons W H)))
      (define centered-layout? (or (slide-theme-centered? theme) (memq (slide-layout s) '(title section))))
      (for ([fr (in-list (place-frames d s))])
        (match-define (cons f r) fr)
        (when (text-frame? f)
          (define-values (items total _over) (fit-frame g theme f (frame-doc-at f step) r scale image-of))
          (define fx (+ x (* scale (rect-x r))))
          (define fy (+ y (* scale (rect-y r))))
          (define fh (* scale (rect-h r)))
          ;; titles sit at the bottom of their band; centred layouts centre vertically
          (define top
            (cond [(and (eq? (frame-kind f) 'title) (not (memq (slide-layout s) '(title section)))) (+ fy (- fh total))]
                  [(and (eq? (frame-kind f) 'title) (memq (slide-layout s) '(title section))) (+ fy (- fh total))]
                  [(and centered-layout? (not (memq (slide-layout s) '(title section)))) (+ fy (max 0 (/ (- fh total) 2)))]
                  [else fy]))
          (draw-items! g theme items fx top (* scale (rect-w r)) centered-layout?)))
      ;; header, footer and page number
      (define small (font-for (slide-theme-body-face theme) (* scale 16)))
      (define m (* scale (slide-margin d)))
      (define (attr k) (let ([v (hash-ref (slide-attrs s) k (hash-ref (deck-meta d) k #f))]) (and (string? v) (not (string=? v "")) v)))
      (define header (attr 'header))
      (define footer (attr 'footer))
      (define muted (slide-theme-muted theme))
      (when header (draw-text! g header (+ x m) (+ y (* 0.35 m)) small muted))
      (when footer (draw-text!/base g footer (+ x m) (+ y H (* -0.4 m)) small muted))
      (when (and number (paginate? d s))
        (define label (number->string number))
        (draw-text!/base g label (+ x W (- m) (- (text-width g label small))) (+ y H (* -0.4 m)) small muted))))
  (void))

(define (paginate? d s)
  (define v (hash-ref (slide-attrs s) 'paginate (hash-ref (deck-meta d) 'paginate #f)))
  (and (member (if (string? v) (string-downcase (string-trim v)) v) '("true" #t "yes")) #t))

;; Whether some frame's text does not fit even at half size: the viewer says so.
(define (slide-overflows? d s)
  (define g (measure-gfx))
  (define theme (deck-slide-theme d s))
  (for/or ([fr (in-list (place-frames d s))] #:when (text-frame? (car fr)))
    (define-values (_i _t over) (fit-frame g theme (car fr) (frame-content (car fr)) (cdr fr) 1 no-images))
    over))

(module+ test
  (require rackunit (only-in racket/draw make-bitmap)
           "../../../rackmac-mdslides/main.rkt")
  (define text "---\nmarp: true\npaginate: true\nfooter: Rackmac\n---\n\n# Hello\n\nA **bold** start, and [a link](https://example.org).\n\n---\n\n# Plan\n\n- one\n  - nested\n- two\n\n```\n(+ 1 2)\n```\n\n| a | b |\n|---|---|\n| 1 | 2 |\n\n---\n\n<!-- _class: invert lead -->\n# The end\n")
  (define d (slides-view-deck (slides-lens-get md-slides-lens (read-md-deck text))))
  (define bm (make-bitmap 480 270))
  (define g (->gfx (send bm make-dc)))
  (for ([s (in-list (deck-slides d))] [i (in-naturals 1)])
    (check-not-exn (lambda () (draw-slide! g d s #:scale 0.5 #:number i))))
  ;; invert: a dark page
  (define last (last-pair (deck-slides d)))
  (draw-slide! g d (car last) #:scale 0.5)
  (define px (make-bytes 4))
  (send bm get-argb-pixels 2 2 1 1 px)
  (check-true (< (bytes-ref px 1) 100) "the inverted slide is dark")
  (check-equal? (slide-theme-centered? (deck-slide-theme d (car last))) #t)
  (check-false (slide-overflows? d (car (deck-slides d))))
  ;; a picture that is not there shows its alt text, and a loader reads nothing for a URL
  (check-false ((image-loader #f) "https://example.org/x.png"))
  (check-equal? (color-of "#369") (make-color 51 102 153))
  (check-false (color-of "url(x)")))
