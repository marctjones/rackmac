#lang racket/base
;; A Docling picture (docling-view.rkt, docs/DOCLING-MODE-DESIGN.md): the image the document
;; carries, scaled to fit the page. Docling stores pictures as data: URIs (often megabytes of
;; base64) or, in its "referenced" mode, as a path next to the JSON; either way the image is
;; decoded only when the picture is first drawn, and its size until then comes from the
;; document's own `image.size`, so a long document with many pictures opens without decoding
;; any that are never scrolled to. A picture whose image cannot be read draws as a labeled box.
;;
;; A foreign snip (one position, no text): pictures are not part of the document's words.
(require racket/class racket/gui/base racket/string net/base64
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide picture-snip% max-picture-width picture-source)

(define max-picture-width 480)
(define placeholder-size '(160 . 90))
(define max-placeholder-height 320)      ; a full-page figure's placeholder does not fill the screen

(define picture-snip-class
  (let ([c (make-object snip-class%)])
    (send c set-classname "rackmac:docling-picture")
    (send c set-version 1)
    c))

;; Where a picture's bytes come from: a data: URI's payload, or a relative path under `dir`
;; (never an absolute path, never one that climbs out with ".."). #f when neither.
(define (picture-source uri dir)
  (cond
    [(not (string? uri)) #f]
    ;; matched on the first characters only: the payload can be megabytes, copied only if drawn
    [(regexp-match #rx"^data:image/[a-z+.-]+;base64," uri 0 (min 80 (string-length uri)))
     => (lambda (m)
          (define start (string-length (car m)))
          (lambda () (base64-decode (string->bytes/latin-1 uri (char->integer #\?) start))))]
    [(and dir (not (regexp-match? #rx"^[a-z]+:" uri)) (relative-path? uri)
          (not (member ".." (string-split uri "/"))))
     (define p (build-path dir uri))
     (and (file-exists? p) (lambda () (call-with-input-file p (lambda (in) (read-bytes (file-size p) in)))))]
    [else #f]))

(define picture-snip%
  (class snip%
    ;; source: a thunk giving the image's bytes, or #f. label: what a placeholder says. on-click: called
    ;; with the snip when a placeholder is clicked (a PDF's picture opens its source page), or #f.
    (init-field source [width #f] [height #f] [label "picture"] [on-click #f])
    (super-new)
    (send this set-snipclass picture-snip-class)
    (send this set-count 1)
    (when on-click (send this set-flags (cons 'handles-events (send this get-flags))))
    (define/override (on-event dc x y editorx editory event)
      (when (and on-click (send event button-down? 'left)) (on-click this)))
    (define/override (adjust-cursor dc x y editorx editory event)
      (and on-click (make-object cursor% 'hand)))

    (define bitmap #f)           ; decoded and scaled, once drawn
    (define failed? (not source))

    (define (decode!)
      (unless (or bitmap failed?)
        (define bm (with-handlers ([exn:fail? (lambda (e) #f)])
                     (read-bitmap (open-input-bytes (source)))))
        (cond
          [(and bm (send bm ok?))
           (unless (and width height) (set! width (send bm get-width)) (set! height (send bm get-height)))
           (define-values (w h) (target-size))
           (set! bitmap
                 (if (and (= w (send bm get-width)) (= h (send bm get-height)))
                     bm
                     (let* ([small (make-bitmap w h)] [dc (new bitmap-dc% [bitmap small])])
                       (send dc set-smoothing 'smoothed)
                       (send dc set-scale (/ w (send bm get-width)) (/ h (send bm get-height)))
                       (send dc draw-bitmap bm 0 0)
                       (send dc set-bitmap #f)
                       small)))]
          [else (set! failed? #t)])))

    ;; The size on the page: the document's size (or the image's, once decoded), scaled down to
    ;; fit; a box of fixed size when neither is known. A placeholder with a size (a PDF picture's box)
    ;; keeps its proportions, no taller than `max-placeholder-height`.
    (define (target-size)
      (cond
        [(and (real? width) (real? height) (> width 0) (> height 0))
         (define scale (min 1 (/ max-picture-width width) (if source 1 (/ max-placeholder-height height))))
         (values (max 1 (inexact->exact (round (* scale width)))) (max 1 (inexact->exact (round (* scale height)))))]
        [else (values (car placeholder-size) (cdr placeholder-size))]))
    ;; A placeholder is at least big enough for its label (a small logo's box would hide it).
    (define (placeholder-extent [dc #f])
      (define-values (w h)
        (if (and (not source) (real? width) (real? height) (> width 0) (> height 0))
            (target-size)
            (values (car placeholder-size) (cdr placeholder-size))))
      (cond
        [(not dc) (values w h)]
        [else
         (define parts (regexp-split #rx" — " label))
         (define-values (lw lh) (for/fold ([mw 0] [mh 0]) ([s (in-list parts)])
                                  (define-values (tw th td ta) (send dc get-text-extent s))
                                  (values (max mw tw) (+ mh th 2))))
         (values (max w (inexact->exact (ceiling (+ lw 16)))) (max h (inexact->exact (ceiling (+ lh 12)))))]))
    ;; The size drawn, as (width . height) (for tests).
    (define/public (drawn-size [dc #f])
      (define-values (w h) (if failed? (placeholder-extent dc) (target-size)))
      (cons w h))

    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
      (unless (or (and width height) failed?) (decode!))       ; no size in the document: decode now
      (define-values (tw th) (if failed? (placeholder-extent dc) (target-size)))
      (when w (set-box! w tw))
      (when h (set-box! h th))
      (when descent (set-box! descent 0))
      (when space (set-box! space 0))
      (when lspace (set-box! lspace 0))
      (when rspace (set-box! rspace 0)))

    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (decode!)
      (cond
        [bitmap (send dc draw-bitmap bitmap x y)]
        [else
         (define-values (tw th) (placeholder-extent dc))
         (define old-pen (send dc get-pen))
         (define old-brush (send dc get-brush))
         (define old-fg (send dc get-text-foreground))
         (send dc set-pen (color-token 'stroke) 1 'solid)
         (send dc set-brush (color-token 'line-highlight) 'solid)
         (send dc draw-rectangle x y tw th)
         ;; "what — what a click does": the second part on its own line, in the accent (a link's color)
         (define parts (regexp-split #rx" — " label))
         (send dc set-text-foreground (color-token 'text-2))
         (send dc draw-text (car parts) (+ x 8) (+ y 6))
         (when (pair? (cdr parts))
           (define-values (lw lh ld la) (send dc get-text-extent (car parts)))
           (send dc set-text-foreground (color-token 'accent))
           (send dc draw-text (cadr parts) (+ x 8) (+ y 8 lh)))
         (send dc set-pen old-pen)
         (send dc set-brush old-brush)
         (send dc set-text-foreground old-fg)]))

    (define/override (copy)
      (define c (new picture-snip% [source source] [width width] [height height] [label label] [on-click on-click]))
      (send c set-style (send this get-style))
      c)))
