#lang racket/base
;; Checkboxes, image previews and links for Markdown in the engine's view: F3's file (docs/TEXT-ENGINE-
;; DESIGN.md §8, Phase 4, F0 "Who owns which part of view.rkt"). F0 puts here what proves the two
;; decoration kinds the view could not draw before:
;;
;;  - a task's `[ ]` or `[x]` (after `-`, `*` or `+` at a line's start) is a `replace` decoration of
;;    kind 'checkbox, drawn as a box (ticked in `accent` when done); a click on it changes the one
;;    character inside the brackets, as one transaction and one undo step (view.rkt's
;;    click-replace!). The text stays `[ ]` or `[x]`: Copy copies it and Save writes it.
;;  - a line holding an image `![alt](path)` gets a widget of kind 'image at its end: the picture,
;;    scaled to fit the measure and at most 280 px tall, drawn below the line; a path that does not
;;    load shows a quiet box with the path. The widget takes no text and no caret position.
;;
;; F3 adds links (⌘-click, the hover), the other task states md-checkbox.rkt knows, images that are
;; not alone on their line, and reading the items from the structure field instead of a line scan.
(require racket/class racket/draw racket/path racket/file racket/math
         "../text-lib.rkt" "../ui/gfx.rkt" "../ui/tokens.rkt"
         "line-decorations.rkt" "view-kinds.rkt" "engine-extensions.rkt")
(provide md-inline-extension md-inline-field image-size-cache-clear!)

;; ---- what a line holds ----

(define (scan t from to)
  (define line (text-ref-string t from to))
  (append
   (let ([m (regexp-match-positions #rx"^[ \t]*[-*+][ \t]+(\\[[ xX]\\])" line)])
     (if m
         (let* ([b (+ from (caadr m))] [checked? (not (char=? (string-ref line (add1 (caadr m))) #\space))])
           (list (decoration-replace b (+ b 3) (list 'checkbox checked?))))
         '()))
   (let ([m (regexp-match #rx"!\\[[^]]*\\]\\(([^) \t]+)[^)]*\\)" line)])
     (if m (list (decoration-widget to (list 'image (cadr m)) #:side 'before)) '()))))

(define-values (md-inline-extension md-inline-field) (line-decoration-extension 'md-inline scan))
(register-engine-extension! 'markdown 'md-inline md-inline-extension #:priority 210)

;; ---- the checkbox ----

(define (box-size font) (let-values ([(w h d a) (text-extent (measure-gfx) "X" font)]) (round (* 0.8 (- h d)))))

(register-replace-kind!
 'checkbox
 #:width (lambda (spec font) (+ (box-size font) 8))
 #:draw (lambda (g spec x y w h ctx)
          (define s (box-size (hash-ref ctx 'font)))
          (define bx (+ x 3)) (define by (+ y (round (/ (- h s) 2))))
          (gfx-set-smoothing! g 'smoothed)
          (cond
            [(cadr spec)
             (fill-rounded-rect! g (token 'accent) bx by s s 3)
             (define p (make-path))
             (path-move-to! p (* 0.22 s) (* 0.52 s))
             (path-line-to! p (* 0.42 s) (* 0.72 s))
             (path-line-to! p (* 0.78 s) (* 0.30 s))
             (path-line-to! p (* 0.70 s) (* 0.22 s))
             (path-line-to! p (* 0.42 s) (* 0.56 s))
             (path-line-to! p (* 0.30 s) (* 0.44 s))
             (path-close! p)
             (fill-path! g (token 'surface) p bx by)]
            [else (stroke-rounded-rect! g (token 'text-2) 1.5 (+ bx 0.75) (+ by 0.75) (- s 1.5) (- s 1.5) 3)])
          (gfx-set-smoothing! g 'aligned))
 #:click (lambda (spec from to s)
           ;; the one character between the brackets: the decoration survives the edit (its ends do
           ;; not move) and the line is scanned again, so the box shows the new state
           (list (list (add1 from) (+ from 2) (if (cadr spec) " " "x")))))

;; ---- the image preview ----

(define max-h 280)
;; full path -> (cons modify-seconds bitmap-or-#f)
(define images (make-hash))
(define (image-size-cache-clear!) (hash-clear! images))
(define (resolve spec ctx)
  (define dest (cadr spec))
  (define dir (hash-ref ctx 'resource-dir #f))
  (cond
    [(regexp-match? #rx"^[a-z]+://" dest) #f]
    [(absolute-path? dest) (string->path dest)]
    [dir (simplify-path (build-path dir dest))]
    [else #f]))
(define (load spec ctx)
  (define p (resolve spec ctx))
  (and p (file-exists? p)
       (let ([m (file-or-directory-modify-seconds p)])
         (define hit (hash-ref images p #f))
         (if (and hit (= (car hit) m))
             (cdr hit)
             (let ([bm (with-handlers ([exn:fail? (lambda (e) #f)])
                         (let ([b (read-bitmap p #:try-@2x? #f)]) (and (send b ok?) b)))])
               (hash-set! images p (cons m bm))
               bm)))))

(register-widget-kind!
 'image
 #:size (lambda (spec ctx max-w)
          (define bm (load spec ctx))
          (cond
            [bm
             (define iw (send bm get-width)) (define ih (send bm get-height))
             (define k (min 1 (/ max-w iw) (/ max-h ih)))
             (values (max 1 (exact-round (* k iw))) (max 1 (exact-round (* k ih))))]
            [else (values (min max-w 320) 36)]))
 #:draw (lambda (g spec x y w h ctx)
          (define bm (load spec ctx))
          (cond
            [bm (draw-image-scaled! g bm x y w h)]
            [else
             (fill-rect! g (token 'line-highlight) x y w h)
             (draw-text! g (format "Image not found: ~a" (cadr spec)) (+ x 10) (+ y 9)
                         (hash-ref ctx 'font) (token 'text-2))])))
