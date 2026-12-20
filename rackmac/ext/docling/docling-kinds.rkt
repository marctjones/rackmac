#lang racket/base
;; How the engine's view draws a Docling page's units (F5+F5b; docling-page.rkt derives the decorations):
;; the replace kinds a page's heads, line breaks, tables, pictures and key-value regions are drawn by.
;;
;;   (vector 'dl-head glyph ts)          a paragraph's head: its list marker or checkbox (glyph, "" for
;;                                       none, then 0 wide) in the paragraph's first run's text-style
;;   (vector 'dl-break ch ts)            a line break inside an item's text, drawn as ↵ (␍ for a return)
;;   (vector 'dl-table rows cols cells)  the grid (docling-table.rkt), a box as tall as the grid
;;   (vector 'dl-picture uri dir w h label paged?)
;;                                       the picture the document carries (a data: URI or a path under
;;                                       dir), scaled to fit; a labeled placeholder when it cannot be
;;                                       read; on a page from a PDF (paged?) a click opens its source page
;;   (vector 'dl-kv entries loose title open?)
;;                                       a key-value region or form as a list, its summary line first;
;;                                       a click on it opens or closes the list
(require racket/class racket/draw racket/list racket/string racket/math racket/vector
         "../../../rally/gfx.rkt" "../../ui/tokens.rkt" "../../text-lib.rkt"
         "../../text-engine/view-kinds.rkt" "docling-page.rkt"
         (only-in "docling-table.rkt" table-box draw-table!)
         (only-in "docling-picture.rkt" picture-source max-picture-width)
         (only-in "../../hook.rkt" run-hook)
         (only-in "../../buffer-api.rkt" view-buffer) (only-in "../../text-engine/document.rkt" engine-document-of))
(provide picture-box kv-lines)

(define (font-of ctx ts)
  (define f (hash-ref ctx 'font #f))
  (if (and f ts) (style-font f ts) f))
(define (ink-of ctx ts)
  (if (and ts (text-style-color ts)) (token (text-style-color ts)) (hash-ref ctx 'ink (lambda () (token 'text)))))

;; ---- heads and breaks ----------------------------------------------------------------------------------

(define (glyph-width glyph f) (if (string=? glyph "") 0 (text-width (measure-gfx) glyph f)))
;; A glyph's top in a band of height h, its baseline where the band's text would be (centered).
(define (glyph-y g s f y h)
  (define-values (w th d a) (text-extent g s f))
  (+ y (exact-floor (/ (- h th) 2))))

(register-replace-kind!
 'dl-head
 #:width (lambda (spec font) (glyph-width (vector-ref spec 1) (if (vector-ref spec 2) (style-font font (vector-ref spec 2)) font)))
 #:draw (lambda (g spec x y w h ctx)
          (define glyph (vector-ref spec 1))
          (unless (string=? glyph "")
            (define f (font-of ctx (vector-ref spec 2)))
            (draw-text! g glyph x (glyph-y g glyph f y h) f (ink-of ctx (vector-ref spec 2))))))

(define (break-glyph spec) (if (eqv? (vector-ref spec 1) #\return) "␍" "↵"))
(register-replace-kind!
 'dl-break
 #:width (lambda (spec font) (glyph-width (break-glyph spec) (if (vector-ref spec 2) (style-font font (vector-ref spec 2)) font)))
 #:draw (lambda (g spec x y w h ctx)
          (define f (font-of ctx (vector-ref spec 2)))
          (draw-text! g (break-glyph spec) x (glyph-y g (break-glyph spec) f y h) f (token 'text-disabled))))

;; A page line's rule: as wide as the room less the page number after it, a hairline across the middle.
(register-replace-kind!
 'dl-rule
 #:size (lambda (spec ctx max-w)
          (define f (font-of ctx (vector-ref spec 2)))
          (values (max 0 (exact-floor (- max-w (text-width (measure-gfx) (vector-ref spec 1) f) 12))) 1))
 #:draw (lambda (g spec x y w h ctx)
          (when (> w 8)
            (stroke-line! g (token 'stroke) 1 x (+ y (exact-floor (/ h 2)) 0.5) (+ x w -8) (+ y (exact-floor (/ h 2)) 0.5)))))

;; ---- tables ------------------------------------------------------------------------------------------

;; The room a table drawn w wide was laid out for (its size records it), so drawing uses that layout.
(define rooms (make-weak-hash))
(define (table-room spec font w)
  (hash-ref (hash-ref! rooms spec make-hash) (cons font w) w))
(define (note-room! spec font room w) (hash-set! (hash-ref! rooms spec make-hash) (cons font w) room))
(register-replace-kind!
 'dl-table
 #:size (lambda (spec ctx max-w)
          (define f (hash-ref ctx 'font))
          (define-values (w h) (table-box (vector-ref spec 1) (vector-ref spec 2) (vector-ref spec 3) f max-w))
          (note-room! spec f max-w w)
          (values w h))
 #:draw (lambda (g spec x y w h ctx)
          (define f (hash-ref ctx 'font))
          (draw-table! g x y (vector-ref spec 1) (vector-ref spec 2) (vector-ref spec 3) f (table-room spec f w)
                       (hash-ref ctx 'ink (lambda () (token 'text))))))

;; ---- pictures ----------------------------------------------------------------------------------------

(define placeholder-size '(160 . 90))
(define max-placeholder-height 320)

;; Decoded pictures, by their spec (a data: URI is compared by identity first, so this is cheap).
(define bitmaps (make-weak-hash))
(define (decoded spec)
  (hash-ref! bitmaps spec
             (lambda ()
               (define source (picture-source (vector-ref spec 1) (vector-ref spec 2)))
               (define bm (and source (with-handlers ([exn:fail? (lambda (e) #f)]) (read-bitmap (open-input-bytes (source))))))
               (and bm (send bm ok?) bm))))

;; The picture's size on the page: the document's size (or the image's), scaled to fit
;; `max-picture-width` and the room; a placeholder at least as big as its label.
(define (picture-box spec room)
  (define label (vector-ref spec 5))
  (define has-source? (and (picture-source (vector-ref spec 1) (vector-ref spec 2)) #t))
  (define-values (w h)
    (let ([w (vector-ref spec 3)] [h (vector-ref spec 4)])
      (cond
        [(and (real? w) (real? h) (> w 0) (> h 0)) (values w h)]
        [(and has-source? (decoded spec)) => (lambda (bm) (values (send bm get-width) (send bm get-height)))]
        [else (values #f #f)])))
  (define bm (and has-source? (decoded spec)))
  (cond
    [(and w h (or bm (not has-source?)) (or bm (vector-ref spec 6)))
     (define scale (min 1 (/ (min max-picture-width room) w) (if bm 1 (/ max-placeholder-height h))))
     (define-values (sw sh) (values (max 1 (exact-round (* scale w))) (max 1 (exact-round (* scale h)))))
     (if bm (values sw sh) (label-box label sw sh))]
    [else (label-box label (car placeholder-size) (cdr placeholder-size))]))
(define (label-box label w h)
  (define g (measure-gfx))
  (define f (make-font #:size 12 #:family 'swiss))
  (define-values (lw lh)
    (for/fold ([mw 0] [mh 0]) ([s (in-list (regexp-split #rx" — " label))])
      (define-values (tw th td ta) (text-extent g s f))
      (values (max mw tw) (+ mh th 2))))
  (values (max w (exact-ceiling (+ lw 16))) (max h (exact-ceiling (+ lh 12)))))

(register-replace-kind!
 'dl-picture
 #:size (lambda (spec ctx max-w) (picture-box spec max-w))
 #:draw (lambda (g spec x y w h ctx)
          (define bm (decoded spec))
          (cond
            [bm (draw-image-scaled! g bm x y w h)]
            [else
             (fill-rect! g (token 'line-highlight) x y w h)
             (stroke-rect! g (token 'stroke) 1 (+ x 0.5) (+ y 0.5) (sub1 w) (sub1 h))
             (define f (make-font #:size 12 #:family 'swiss))
             (define parts (regexp-split #rx" — " (vector-ref spec 5)))
             (draw-text! g (car parts) (+ x 8) (+ y 6) f (token 'text-2))
             (when (pair? (cdr parts))
               (define-values (lw lh ld la) (text-extent g (car parts) f))
               (draw-text! g (cadr parts) (+ x 8) (+ y 8 lh) f (token 'accent)))]))
 ;; a PDF's picture with no image: the caret on it, then its source page (lang-docling.rkt answers the
 ;; hook, which follows the caret)
 #:click (lambda (spec from to s view)
           (when (vector-ref spec 6)
             (define b (view-buffer view))   ; the tab clicked in (VIEW-API-A), not the current one
             (define d (and b (engine-document-of b)))
             (when d
               (send d set-position from)
               (run-hook 'docling-show-source-page b)))
           #f))

;; ---- key-value regions ---------------------------------------------------------------------------------

(define kv-indent 24)
(define kv-pad 4)
(define (group n) (let loop ([s (number->string n)])
                    (if (> (string-length s) 3)
                        (string-append (loop (substring s 0 (- (string-length s) 3))) "," (substring s (- (string-length s) 3)))
                        s)))
;; The lines drawn: (list text bold? indent color).
(define (kv-lines spec)
  (define entries (vector-ref spec 1)) (define loose (vector-ref spec 2))
  (define title (vector-ref spec 3)) (define open? (vector-ref spec 4))
  (define nv (for/sum ([e (in-list entries)]) (length (cdr e))))
  (define summary (format "~a: ~a ~a, ~a ~a — ~a" title (group (length entries)) (if (= 1 (length entries)) "key" "keys")
                          (group nv) (if (= 1 nv) "value" "values") (if open? "Hide" "Show")))
  (append
   (list (list summary #t 0 'text-2))
   (if open?
       (append
        (append* (for/list ([e (in-list entries)])
                   (cons (list (car e) #t 0 'text) (for/list ([v (in-list (cdr e))]) (list v #f kv-indent 'text)))))
        (if (null? loose) '()
            (cons (list "Other cells" #t 0 'text-2) (for/list ([v (in-list loose)]) (list v #f kv-indent 'text)))))
       '())))
(define (bold-of f) (make-font #:size (send f get-size) #:face (send f get-face) #:family (send f get-family)
                               #:weight 'bold #:size-in-pixels? (send f get-size-in-pixels)))
(register-replace-kind!
 'dl-kv
 #:size (lambda (spec ctx max-w)
          (define f (hash-ref ctx 'font)) (define b (bold-of f))
          (define g (measure-gfx))
          (define-values (lw lh ld la) (text-extent g "Xg" f))
          (define lines (kv-lines spec))
          (values (min max-w (+ (* 2 kv-pad) (for/fold ([m 0]) ([l (in-list lines)])
                                               (max m (+ (caddr l) (text-width g (car l) (if (cadr l) b f)))))))
                  (exact-ceiling (+ (* 2 kv-pad) (* lh (length lines))))))
 #:draw (lambda (g spec x y w h ctx)
          (define f (hash-ref ctx 'font)) (define b (bold-of f))
          (define-values (lw lh ld la) (text-extent g "Xg" f))
          (for ([l (in-list (kv-lines spec))] [k (in-naturals)])
            (draw-text! g (car l) (+ x kv-pad (caddr l)) (+ y kv-pad (* k lh)) (if (cadr l) b f) (token (cadddr l)))))
 ;; a click opens or closes the list: the unit's spec changes (no text, no undo step)
 #:click (lambda (spec from to s)
           ;; [from, to) may start at the item's head (one replace with it): toggle the float's own unit
           (define u (for/first ([u (in-list (state-units-list s))]
                                 #:when (and (dl-float? (caddr u)) (<= from (car u)) (<= (cadr u) to)
                                             (eq? (vector-ref (dl-float-spec (caddr u)) 0) 'dl-kv)))
                       u))
           (define open (vector-copy spec))
           (vector-set! open 4 (not (vector-ref spec 4)))
           (and u (list (effect page-effect (list 'add (list (list (car u) (cadr u) (dl-float (vector->immutable-vector open))))))))))

;; The hooks this module runs, in the table extensions read (hardening item 2: a feature's hooks are its own).
(require (only-in "../../hook-names.rkt" declare-hook!))
(declare-hook! 'docling-show-source-page '(editor) "Show Source Page should follow the caret" #:public? #f)
