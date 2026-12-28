#lang racket/base
;; How a workbook's cells look: xl/styles.xml and the colours of its theme, as one look for each style that a cell can name.
(require racket/contract/base racket/list racket/string "../rackmac-docx/xml.rkt" "number-format.rkt" "scan.rkt" "sheet.rkt")
(provide (contract-out [read-looks (-> (or/c #f x?) (or/c #f x?) (vectorof look? #:flat? #t))]))

(define most-looks 100000)

;; Names without their prefix, as programs differ in whether they write one.
(define (local-name e) (string->symbol (last (string-split (symbol->string (x-name e)) ":"))))
(define (kids e name) (if e (filter (lambda (k) (eq? (local-name k) name)) (x-elements e)) '()))
(define (kid e name) (let ([its (kids e name)]) (and (pair? its) (car its))))
(define (number-in e name) (let ([s (and e (x-attr e name))]) (and s (read-number s))))
(define (index-in e name) (let ([n (number-in e name)]) (if (exact-nonnegative-integer? n) n 0)))
;; <b/> and <b val="1"/> are on, <b val="0"/> is off.
(define (on? e) (and e (not (member (x-attr e 'val "1") '("0" "false" "none")))))

(define (read-looks styles theme)
  (define root styles)
  (define theme-colors (read-theme theme))
  (define palette
    (let ([own (for/list ([e (in-list (kids (kid (kid root 'colors) 'indexedColors) 'rgbColor))]) (rgb->color (x-attr e 'rgb "")))])
      (if (null? own) old-palette (list->vector own))))
  (define (color-of e)
    (and e
         (let ([base (cond [(x-attr e 'rgb) => rgb->color]
                           [(x-attr e 'theme) (vector-ref-or theme-colors (index-in e 'theme))]
                           [(x-attr e 'indexed) (vector-ref-or palette (index-in e 'indexed))]
                           [else #f])])
           (and base (tinted base (or (number-in e 'tint) 0))))))
  ;; Text in the theme's own dark colour is ordinary text, and takes the window's.
  (define (ink-of e)
    (and e (not (and (equal? (x-attr e 'theme) "1") (not (x-attr e 'tint)))) (not (equal? (x-attr e 'indexed) "64")) (color-of e)))
  (define formats
    (for/hasheqv ([e (in-list (kids (kid root 'numFmts) 'numFmt))]) (values (index-in e 'numFmtId) (let ([code (x-attr e 'formatCode "")]) (if (string=? code "") general-format (parse-number-format code))))))
  (define built (make-hasheqv))
  (define (format-of id)
    (cond [(hash-ref formats id #f)] [(string=? (built-in-format id) "General") general-format]
          [else (hash-ref! built id (lambda () (parse-number-format (built-in-format id))))]))
  (define fonts (list->vector (kids (kid root 'fonts) 'font)))
  (define fills (for/vector ([e (in-list (kids (kid root 'fills) 'fill))]) (fill-of (kid e 'patternFill) color-of)))
  (define borders
    (for/vector ([e (in-list (kids (kid root 'borders) 'border))])
      (for*/list ([side (in-list '(left right top bottom))] [s (in-value (kid e side))] [kind (in-value (and s (string->symbol (x-attr s 'style "none"))))] #:when (memq kind border-kinds))
        (define color (kid s 'color))
        (border side (and color (not (equal? (x-attr color 'indexed) "64")) (color-of color)) kind))))
  (define usual-size (or (number-in (kid (vector-ref-or fonts 0) 'sz) 'val) 11))
  (define all (kids (kid root 'cellXfs) 'xf))
  (define made
    (for/vector ([e (in-list (if (> (length all) most-looks) (take all most-looks) all))])
      (define font (vector-ref-or fonts (index-in e 'fontId)))
      (define alignment (kid e 'alignment))
      (define size (number-in (kid font 'sz) 'val))
      (look (format-of (index-in e 'numFmtId))
            (on? (kid font 'b)) (on? (kid font 'i)) (on? (kid font 'u)) (on? (kid font 'strike))
            (and size (<= 1 size 409) (not (= size usual-size)) (/ size usual-size))
            (ink-of (kid font 'color))
            (vector-ref-or fills (index-in e 'fillId))
            (and alignment
                 (case (x-attr alignment 'horizontal "general")
                   [("left" "justify" "fill" "distributed") 'start] [("center" "centerContinuous") 'center] [("right") 'end] [else #f]))
            (case (if alignment (x-attr alignment 'vertical "bottom") "bottom") [("top") 'top] [("center" "justify" "distributed") 'center] [else 'bottom])
            (and alignment (member (x-attr alignment 'wrapText "0") '("1" "true")) #t)
            (or (vector-ref-or borders (index-in e 'borderId)) '())
            (font-in (let ([n (kid font 'name)]) (and n (x-attr n 'val))) (or size usual-size)))))
  (if (zero? (vector-length made)) (vector plain-look) made))
(define (vector-ref-or v i) (and (< -1 i (vector-length v)) (vector-ref v i)))

;; What a look has of a font, when that can be shown.
(define (font-in name points) (and name (not (string=? (string-trim name) "")) (<= 1 points 409) (cons (string->immutable-string name) points)))

;; A pattern of dots or lines is shown as its first colour, thinned over the second, as it looks from afar.
(define (fill-of e color-of)
  (define pattern (if e (x-attr e 'patternType "none") "none"))
  (define front (and e (color-of (kid e 'fgColor))))
  (define back (or (and e (color-of (kid e 'bgColor))) "#ffffff"))
  (case pattern
    [("none") #f]
    [("solid") front]
    [("gray125") (mixed (or front "#000000") back 1/8)]
    [("gray0625") (mixed (or front "#000000") back 1/16)]
    [("lightGray") (mixed (or front "#000000") back 1/4)]
    [("darkGray") (mixed (or front "#000000") back 3/4)]
    [("lightDown" "lightUp" "lightHorizontal" "lightVertical") (mixed (or front "#000000") back 1/4)]
    [("lightTrellis") (mixed (or front "#000000") back 3/8)]
    [("lightGrid") (mixed (or front "#000000") back 7/16)]
    [("darkTrellis") (mixed (or front "#000000") back 3/4)]
    [else (mixed (or front "#000000") back 1/2)]))

;; ---- colours ----------------------------------------------------------------------------------------

;; "FF8800" or "FFFF8800", whose first two digits every program ignores.
(define (rgb->color s)
  (define m (regexp-match #px"^(?:[0-9a-fA-F]{2})?([0-9a-fA-F]{6})$" s))
  (and m (string-append "#" (string-downcase (cadr m)))))
(define (channels c) (for/list ([i (in-list '(1 3 5))]) (string->number (substring c i (+ i 2)) 16)))
(define (color-of-channels all)
  (string-append* "#" (for/list ([v (in-list all)]) (let ([s (number->string (max 0 (min 255 (inexact->exact (round v)))) 16)]) (if (= (string-length s) 1) (string-append "0" s) s)))))
(define (mixed over under part)
  (color-of-channels (for/list ([a (in-list (channels over))] [b (in-list (channels under))]) (+ (* a part) (* b (- 1 part))))))
;; Lighter or darker by a part of the way, from -1 to 1: the colour's lightness moves, and its hue and saturation stay (ECMA-376 part 1, 18.8.19). A light yellow made
;; darker is so an olive, and not the grey that is on its way to black.
(define (tinted c tint)
  (define rgb (channels c))
  (define-values (low high) (values (apply min rgb) (apply max rgb)))
  (define (room light) (- 255 (abs (- (* 2 light) 255))))      ; how far apart the channels can be at a lightness
  (define light (/ (+ low high) 2))
  (define its (if (positive? tint) (+ light (* (min 1 tint) (- 255 light))) (* light (+ 1 (max -1 tint)))))
  (define part (if (= low high) 0 (/ (room its) (room light))))
  (if (zero? tint) c (color-of-channels (for/list ([v (in-list rgb)]) (+ its (* part (- v light)))))))

;; In the order that a colour names them: light and dark, each before its pair, though the theme has the dark one first.
(define (read-theme theme)
  (define scheme (kid (kid theme 'themeElements) 'clrScheme))
  (define (named name usual)
    (define e (kid scheme name))
    (define its (and e (let ([all (x-elements e)]) (and (pair? all) (car all)))))
    (or (and its (or (rgb->color (x-attr its 'lastClr "")) (rgb->color (x-attr its 'val "")))) usual))
  (vector (named 'lt1 "#ffffff") (named 'dk1 "#000000") (named 'lt2 "#e7e6e6") (named 'dk2 "#44546a") (named 'accent1 "#4472c4") (named 'accent2 "#ed7d31")
          (named 'accent3 "#a5a5a5") (named 'accent4 "#ffc000") (named 'accent5 "#5b9bd5") (named 'accent6 "#70ad47") (named 'hlink "#0563c1")
          (named 'folHlink "#954f72")))

;; Excel 97's 64 colours, which files still name by number; the first eight are there twice.
(define old-palette
  (let ([basic '("000000" "ffffff" "ff0000" "00ff00" "0000ff" "ffff00" "ff00ff" "00ffff")])
    (for/vector ([s (in-list
                     (append basic basic
                             '("800000" "008000" "000080" "808000" "800080" "008080" "c0c0c0" "808080" "9999ff" "993366" "ffffcc" "ccffff" "660066" "ff8080"
                               "0066cc" "ccccff" "000080" "ff00ff" "ffff00" "00ffff" "800080" "800000" "008080" "0000ff" "00ccff" "ccffff" "ccffcc" "ffff99"
                               "99ccff" "ff99cc" "cc99ff" "ffcc99" "3366ff" "33cccc" "99cc00" "ffcc00" "ff9900" "ff6600" "666699" "969696" "003366" "339966"
                               "003300" "333300" "993300" "993366" "333399" "333333" "000000" "ffffff")))])
      (string-append "#" s))))
