#lang racket/base
;; List markers as text (docs/DOCLING-MODE-DESIGN.md §3 rule 5, dl-lists): Docling stores a list
;; item's marker as the converter saw it, "1.", "(b)", "iv)", "•", so the mode suggests the next
;; one in the same pattern when an item is added and renumbers a list only when asked. Nothing here
;; touches a document; pure (no GUI).
(require racket/list racket/string)
(provide parse-marker marker-style next-marker format-marker renumber-markers roman?)

;; A marker that counts: its prefix, its kind ('number, 'letter or 'roman), its value, whether
;; letters are capital, and its suffix. #f for a bullet, an empty marker, or anything else.
(struct parts (prefix kind n upper? suffix) #:transparent)

(define roman-values '(("m" . 1000) ("cm" . 900) ("d" . 500) ("cd" . 400) ("c" . 100) ("xc" . 90) ("l" . 50)
                       ("xl" . 40) ("x" . 10) ("ix" . 9) ("v" . 5) ("iv" . 4) ("i" . 1)))

(define (int->roman n)
  (let loop ([n n] [vals roman-values] [acc ""])
    (cond [(zero? n) acc]
          [(>= n (cdar vals)) (loop (- n (cdar vals)) vals (string-append acc (caar vals)))]
          [else (loop n (cdr vals) acc)])))

(define (roman->int s)
  (and (regexp-match? #px"^(?i:m{0,3}(cm|cd|d?c{0,3})(xc|xl|l?x{0,3})(ix|iv|v?i{0,3}))$" s)
       (positive? (string-length s))
       (let loop ([s (string-downcase s)] [acc 0])
         (cond [(string=? s "") acc]
               [(for/first ([v (in-list roman-values)] #:when (string-prefix? s (car v))) v)
                => (lambda (v) (loop (substring s (string-length (car v))) (+ acc (cdr v))))]
               [else #f]))))

;; a, b, ..., z, aa, ab, ... (spreadsheet columns)
(define (int->letters n)
  (let loop ([n n] [acc ""])
    (if (zero? n) acc
        (let ([r (modulo (sub1 n) 26)])
          (loop (quotient (sub1 n) 26) (string-append (string (integer->char (+ 97 r))) acc))))))
(define (letters->int s)
  (for/fold ([n 0]) ([c (in-string (string-downcase s))]) (+ (* n 26) (- (char->integer c) 96))))

(define (roman? s) (and (> (string-length s) 1) (roman->int s) #t))

;; `roman-hint?`: read a lone "i" or "v" or "x" as a Roman numeral rather than a letter.
(define (parse-marker m [roman-hint? #f])
  (cond
    [(not (string? m)) #f]
    [(regexp-match #px"^([^0-9A-Za-z]*)([0-9]+)([^0-9A-Za-z]*)$" m)
     => (lambda (x) (parts (cadr x) 'number (string->number (caddr x)) #f (cadddr x)))]
    [(regexp-match #px"^([^0-9A-Za-z]*)([A-Za-z]+)([^0-9A-Za-z]*)$" m)
     => (lambda (x)
          (define word (caddr x))
          (define upper? (char-upper-case? (string-ref word 0)))
          (cond
            [(and (or (roman? word) (and roman-hint? (roman->int word))) (roman->int word))
             => (lambda (n) (parts (cadr x) 'roman n upper? (cadddr x)))]
            [(= (string-length word) 1)
             (parts (cadr x) 'letter (letters->int word) upper? (cadddr x))]
            [else #f]))]
    [else #f]))

(define (marker-style p) (parts-kind p))

(define (format-marker p n)
  (define body
    (case (parts-kind p)
      [(number) (number->string n)]
      [(letter) (let ([s (int->letters n)]) (if (parts-upper? p) (string-upcase s) s))]
      [(roman) (let ([s (int->roman n)]) (if (parts-upper? p) (string-upcase s) s))]))
  (string-append (parts-prefix p) body (parts-suffix p)))

;; The marker after `m` in its pattern: "3." -> "4.", "(b)" -> "(c)", "iv)" -> "v)"; a bullet or an
;; empty marker is its own next.
(define (next-marker m [roman-hint? #f])
  (define p (parse-marker m roman-hint?))
  (if p (format-marker p (add1 (parts-n p))) (or m "")))

;; The markers for `count` numbered items following the pattern of `first-marker`, counting from
;; its number (or from 1 when it is not a counting marker, in the "1." pattern). `roman-hint?`: as
;; for parse-marker.
(define (renumber-markers first-marker count [roman-hint? #f])
  (define p (or (parse-marker first-marker roman-hint?) (parts "" 'number 1 #f ".")))
  (for/list ([k (in-range count)]) (format-marker p (+ (parts-n p) k))))
