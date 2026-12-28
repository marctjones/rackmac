#lang racket/base
;; The text of a file that may be in one of the encodings that office programs write, and back in the same one.
(require racket/contract/base)
(provide
 (contract-out
  [bytes->text (-> bytes? string?)]
  [utf-8->text (-> bytes? (or/c #f string?))]            ; without a byte order mark; #f for what is not UTF-8
  ;; In the encoding that the bytes of before had; UTF-8 without any. A character that the old Windows encoding does not have makes it
  ;; UTF-8 with a byte order mark, which Excel needs to see that it is.
  [text->bytes (-> string? (or/c #f bytes?) bytes?)]))

(define utf-8-mark #"\357\273\277")
(define (starts? bs mark) (and (>= (bytes-length bs) (bytes-length mark)) (equal? (subbytes bs 0 (bytes-length mark)) mark)))
(define (encoding-of bs)
  (cond [(starts? bs utf-8-mark) 'utf-8-marked]
        [(starts? bs #"\377\376") 'utf-16le]
        [(starts? bs #"\376\377") 'utf-16be]
        [(bytes-utf-8-length bs) 'utf-8]
        [else 'windows-1252]))

(define (bytes->text bs)
  (case (encoding-of bs)
    [(utf-8) (bytes->string/utf-8 bs)]
    [(utf-8-marked) (bytes->string/utf-8 bs #\uFFFD 3)]
    [(utf-16le) (from-utf-16 bs #f)]
    [(utf-16be) (from-utf-16 bs #t)]
    [else (build-string (bytes-length bs) (lambda (i) (windows-character (bytes-ref bs i))))]))

(define (utf-8->text bs) (and (bytes-utf-8-length bs) (bytes->text bs)))

(define (text->bytes text before)
  (case (if before (encoding-of before) 'utf-8)
    [(utf-8) (string->bytes/utf-8 text)]
    [(utf-8-marked) (bytes-append utf-8-mark (string->bytes/utf-8 text))]
    [(utf-16le) (bytes-append #"\377\376" (to-utf-16 text #f))]
    [(utf-16be) (bytes-append #"\376\377" (to-utf-16 text #t))]
    [else
     (define codes (for/list ([c (in-string text)]) (windows-code c)))
     (if (andmap values codes) (apply bytes codes) (bytes-append utf-8-mark (string->bytes/utf-8 text)))]))

(define (from-utf-16 bs big?)
  (define out (open-output-string))
  (define n (bytes-length bs))
  (define (unit i) (integer-bytes->integer bs #f big? i (+ i 2)))
  (let next ([i 2])
    (when (<= (+ i 2) n)
      (define u (unit i))
      (define low (and (<= #xD800 u #xDBFF) (<= (+ i 4) n) (unit (+ i 2))))
      (cond [(and low (<= #xDC00 low #xDFFF))
             (write-char (integer->char (+ #x10000 (* (- u #xD800) #x400) (- low #xDC00))) out)
             (next (+ i 4))]
            [else (write-char (if (<= #xD800 u #xDFFF) #\uFFFD (integer->char u)) out)
                  (next (+ i 2))])))
  (get-output-string out))
(define (to-utf-16 text big?)
  (define out (open-output-bytes))
  (define (unit! u) (write-bytes (integer->integer-bytes u 2 #f big?) out))
  (for ([c (in-string text)])
    (define n (char->integer c))
    (cond [(< n #x10000) (unit! n)]
          [else (define m (- n #x10000))
                (unit! (+ #xD800 (quotient m #x400)))
                (unit! (+ #xDC00 (remainder m #x400)))]))
  (get-output-bytes out))

;; What 128 to 159 are in Windows' encoding for western Europe. Five of them are nothing, and stay the control characters they are elsewhere.
(define windows-own
  (vector #x20AC #x81 #x201A #x0192 #x201E #x2026 #x2020 #x2021 #x02C6 #x2030 #x0160 #x2039 #x0152 #x8D #x017D #x8F
          #x90 #x2018 #x2019 #x201C #x201D #x2022 #x2013 #x2014 #x02DC #x2122 #x0161 #x203A #x0153 #x9D #x017E #x0178))
(define (windows-character b) (integer->char (if (<= 128 b 159) (vector-ref windows-own (- b 128)) b)))
(define windows-codes (for/hasheqv ([n (in-vector windows-own)] [i (in-naturals 128)]) (values (integer->char n) i)))
(define (windows-code c)
  (define n (char->integer c))
  (if (or (< n 128) (<= 160 n 255)) n (hash-ref windows-codes c #f)))
