#lang racket/base
;; A picture file's bytes as what is drawn, pixels or an SVG drawing: for the pictures a person opens (pictures.rkt), those in notes (text-picture.rkt), in .docx files
;; (docx.rkt) and on slides (slide-pictures.rkt).
(require racket/contract/base racket/math
         (only-in "../rally/rally/draw.rkt" current-picture-limit draw-image-scaled! gfx-backing-scale gfx? picture-size picture? read-picture render-picture) "late.rkt")
(require-late "../rackmac-svg/main.rkt" drawing-height drawing-missing drawing-width looks-like-drawing?)
(require-late "svg-paint.rkt" paint-svg! read-svg-picture svg-picture-drawing svg-picture-heavy? svg-picture-whole? svg-picture?)
(provide
 (contract-out
  ;; levels: the picture, then each half as large as the one before. Drawing one much smaller than it is leaves pixels out, so the level nearest
  ;; above the size it shows at is drawn. drawing: of an SVG file, or #f; with one there may be no levels, since it is drawn sharp at every size.
  [struct shown-picture ([width exact-positive-integer?] [height exact-positive-integer?] [levels vector?] [drawing (or/c #f svg-picture?)] [missing (listof string?)])
    #:omit-constructor]
  [draw-shown! (-> gfx? shown-picture? real? real? (>/c 0) (>/c 0) void?)]          ; in this box, which has its shape
  [with-levels (-> shown-picture? shown-picture?)]                                   ; as pixels, for what can draw nothing else
  ;; It takes its time, and Rally does one at a time. exn:fail:user says why it cannot be shown.
  [read-shown (-> bytes? shown-picture?)]
  [drawing-file? (-> bytes? boolean?)]                                               ; whether it is no pixels but a drawing, by how it begins
  ;; The same picture with other levels.
  [shown-picture-with-levels (-> shown-picture? vector? shown-picture?)]
  ;; Its two halves: the pixels in a file, and what is drawn of them.
  [read-whole (-> bytes? picture?)]
  [shown-of (->* (picture?) (#:missing (listof string?)) shown-picture?)]
  ;; Whether the file of a PNG or JPEG picture ends before the picture does, as after a download that broke off. What there is of it can still be read.
  [cut-off? (-> bytes? boolean?)]
  [most-pixels exact-positive-integer?]
  ;; How many of its pixels stand for one of the screen's units, each way: 2 or 3 for a PNG file that says so, as a screenshot of a sharp screen does, and else 1.
  [picture-density (-> bytes? (or/c 1 2 3))]
  ;; Its width and height, from the file's header alone, or #f.
  [picture-extent (-> bytes? (or/c #f (cons/c exact-positive-integer? exact-positive-integer?)))]
  ;; Which of so many halvings has enough pixels for a zoom, which is how many of the screen's units one of the picture's pixels takes.
  [level-for (-> (and/c real? positive?) exact-positive-integer? exact-nonnegative-integer?)]))

;; missing: what of a picture does not show, in words for the person.
(struct shown-picture (width height levels drawing missing) #:authentic)

(define most-pixels 64000000)      ; four bytes each, for as long as it shows
(define small-enough 256)
(define (levels-of picture wide high)
  (let halve ([p picture] [wide wide] [high high] [all '()])
    (if (<= (max wide high) small-enough)
        (list->vector (reverse (cons p all)))
        (let ([w (max 1 (quotient (add1 wide) 2))] [h (max 1 (quotient (add1 high) 2))])
          (halve (render-picture w h (lambda (g) (draw-image-scaled! g p 0 0 w h))) w h (cons p all))))))
(define (shown-picture-with-levels p levels) (shown-picture (shown-picture-width p) (shown-picture-height p) levels (shown-picture-drawing p) (shown-picture-missing p)))
;; What is plainly a photo is not asked about, since the answer needs what reads drawings.
(define (drawing-file? bytes) (and (not (regexp-match? #rx#"^(?:\211PNG|\377\330\377|GIF8|BM)" bytes)) (looks-like-drawing? bytes)))
(define (read-shown bytes) (if (drawing-file? bytes) (read-drawing bytes) (shown-of (read-whole bytes))))

(define (read-drawing bytes)
  (define left most-pixels)      ; for all pictures in it together
  (define (read-inner inner)
    (define extent (or (picture-extent inner) '(0 . 0)))
    (set! left (- left (* (car extent) (cdr extent))))
    (when (negative? left) (raise-user-error "The pictures in this drawing are too large."))
    (shown-picture-levels (shown-of (read-whole inner))))
  (define its (read-svg-picture bytes read-inner))
  (define d (svg-picture-drawing its))
  (define (whole v) (max 1 (exact-round v)))
  (define shown (shown-picture (whole (drawing-width d)) (whole (drawing-height d)) (vector) its (append (drawing-missing d) (if (svg-picture-whole? its) '() '("pictures that are too large or damaged")))))
  (if (svg-picture-heavy? its)
      (let ([p (with-levels shown)]) (shown-picture (shown-picture-width p) (shown-picture-height p) (shown-picture-levels p) #f (shown-picture-missing p)))
      shown))
(define drawn-wide 3000)       ; or high, the pixels of a drawing where they stand in for it
(define (with-levels p)
  (define-values (wide high) (values (shown-picture-width p) (shown-picture-height p)))
  (cond
    [(positive? (vector-length (shown-picture-levels p))) p]
    [else
     (define k (/ drawn-wide (max wide high)))
     (define-values (w h) (values (max 1 (exact-round (* k wide))) (max 1 (exact-round (* k high)))))
     (shown-picture-with-levels p (levels-of (render-picture w h (lambda (g) (paint-svg! g (shown-picture-drawing p) 0 0 w))) w h))]))

(define (draw-shown! g p x y w h)
  (define levels (shown-picture-levels p))
  (cond
    [(shown-picture-drawing p) => (lambda (d) (paint-svg! g d x y w))]
    [else
     (define-values (finest _high) (picture-size (vector-ref levels 0)))
     (draw-image-scaled! g (vector-ref levels (level-for (/ (* w (gfx-backing-scale g)) finest) (vector-length levels))) x y w h)]))
(define (read-whole bytes)
  (define p
    (parameterize ([current-picture-limit most-pixels])
      (read-picture bytes #:too-large
                    (lambda (wide high)
                      (raise-user-error (format "This picture has ~a \u00D7 ~a pixels. Rackmac shows pictures of up to ~a million pixels." wide high (quotient most-pixels 1000000)))))))
  (unless p (raise-user-error "This picture cannot be shown. It is damaged."))
  p)
(define (shown-of p #:missing [missing '()])
  (define-values (wide high) (picture-size p))
  (shown-picture wide high (levels-of p wide high) #f missing))
(define (cut-off? bytes)
  (define n (bytes-length bytes))
  (define (two at) (integer-bytes->integer bytes #f #t at (+ at 2)))
  (cond
    ;; chunks: a length, a name, what it holds and a checksum. The last is IEND
    [(regexp-match? #rx#"^\211PNG\r\n\32\n" bytes)
     (let next ([at 8])
       (define end (and (<= (+ at 12) n) (+ at 12 (integer-bytes->integer bytes #f #t at (+ at 4)))))
       (cond [(or (not end) (> end n)) #t] [(equal? (subbytes bytes (+ at 4) (+ at 8)) #"IEND") #f] [else (next end)]))]
    ;; segments, up to the first with pixels in it, among which the mark of the end cannot be
    [(regexp-match? #rx#"^\377\330\377" bytes)
     (let next ([at 2])
       (cond [(> (+ at 4) n) #t]
             [(= (two at) #xFFDA) (not (regexp-match? #rx#"\377\331" bytes at))]
             [(< (two at) #xFFC0) #f]              ; not as the standard has it, so nothing is known
             [else (next (+ at 2 (two (+ at 2))))]))]
    [else #f]))
;; The chunk pHYs says how many pixels there are to a metre, and stands before the pixels (PNG specification, 11.3.4.3). A screen has 72 to the inch by a Mac's
;; count and 96 by the others'. Another number is a scanner's or a printer's, and says nothing of a screen.
(define (picture-density bytes)
  (define end (bytes-length bytes))
  (define (number at) (integer-bytes->integer bytes #f #t at (+ at 4)))
  (define (each-metre)
    (let next ([at 8])
      (cond [(> (+ at 12) end) #f]
            [else
             (define-values (size name) (values (number at) (subbytes bytes (+ at 4) (+ at 8))))
             (cond [(equal? name #"IDAT") #f]
                   [(and (equal? name #"pHYs") (= size 9) (<= (+ at 21) end))
                    (and (= (bytes-ref bytes (+ at 16)) 1) (= (number (+ at 8)) (number (+ at 12))) (number (+ at 8)))]
                   [else (next (+ at 12 size))])])))
  (define said (and (regexp-match? #rx#"^\211PNG\r\n\32\n" bytes) (each-metre)))
  (define inch (and said (* said 0.0254)))
  (define (near? n) (and inch (< (abs (- inch n)) 1)))
  (cond [(or (near? 144) (near? 192)) 2] [(or (near? 216) (near? 288)) 3] [else 1]))
;; Kept for as long as somebody has the bytes: Rally does one thing at a time, and a command cannot wait while it writes a large picture.
(define extents (make-weak-hasheq))
(define (picture-extent bytes)
  (define (look)
    (define found (parameterize ([current-picture-limit 1]) (read-picture bytes #:too-large cons)))
    (define extent (if (picture? found) (cons 1 1) found))
    (hash-set! extents bytes extent)
    extent)
  (hash-ref extents bytes look))
(define (level-for zoom count)
  (let halve ([level 0] [size 1/2]) (if (and (< (add1 level) count) (>= size zoom)) (halve (add1 level) (/ size 2)) level)))
