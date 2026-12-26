#lang racket/base
;; How mail writes what is not plain ASCII: base64 and quoted-printable for bytes, character sets for text, and words in headers (RFC 2045, 2047, 2231).
;; What is wrong in a message is read as well as it can be; nothing here raises for it.
(require racket/contract/base racket/string)
(define place/c exact-nonnegative-integer?)
(provide
 (contract-out
  [decode-bytes (-> bytes? place/c place/c symbol? bytes?)]       ; those from one place to another; how: 'base64, 'quoted-printable or 'none
  [bytes->text (-> bytes? (or/c #f string?) string?)]             ; charset: as the message names it, or #f
  [decode-words (-> string? string?)]                             ; =?utf-8?B?...?= in a header
  ;; A header such as text/plain; charset="utf-8": what is before the first semicolon in small letters, and its parameters by name.
  [parse-parameters (-> string? (values string? (hash/c string? string?)))]))

;; ---- bytes ------------------------------------------------------------------------------------------

(define (decode-bytes bs from to how)
  (case how
    [(base64) (decode-base64 bs from to)]
    [(quoted-printable) (decode-quoted bs from to)]
    [else (subbytes bs from to)]))

(define digits
  (let ([v (make-bytes 256 255)])
    (for ([c (in-bytes #"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")] [i (in-naturals)]) (bytes-set! v c i))
    v))
;; What is no digit is passed over, as RFC 2045 asks. Several pieces, each with its own end, can stand one after another.
(define (decode-base64 bs from to)
  (define out (make-bytes (* 3 (quotient (+ (- to from) 3) 4))))
  (let loop ([i from] [held 0] [bits 0] [n 0])
    (cond
      [(= i to) (subbytes out 0 n)]
      [else
       (define c (bytes-ref bs i))
       (define d (bytes-ref digits c))
       (cond
         [(= c 61) (loop (add1 i) 0 0 n)]                    ; =
         [(= d 255) (loop (add1 i) held bits n)]
         [(= bits 0) (loop (add1 i) d 6 n)]
         [else
          (define all (bitwise-ior (arithmetic-shift held 6) d))
          (define left (- bits 2))
          (bytes-set! out n (arithmetic-shift all (- left)))
          (loop (add1 i) (bitwise-and all (sub1 (arithmetic-shift 1 left))) left (add1 n))])])))

(define (hex c) (cond [(<= 48 c 57) (- c 48)] [(<= 65 c 70) (- c 55)] [(<= 97 c 102) (- c 87)] [else #f]))
(define (decode-quoted bs from to #:header? [header? #f] #:sign [sign 61])
  (define out (make-bytes (- to from)))
  (define (at i) (if (< i to) (bytes-ref bs i) 0))
  (let loop ([i from] [n 0])
    (cond
      [(>= i to) (subbytes out 0 n)]
      [else
       (define c (bytes-ref bs i))
       (define-values (high low) (if (= c sign) (values (hex (at (+ i 1))) (hex (at (+ i 2)))) (values #f #f)))
       (define (put! v next) (bytes-set! out n v) (loop next (add1 n)))
       (cond
         [(and high low) (put! (+ (* 16 high) low) (+ i 3))]
         [(and (= c sign) (not header?) (line-goes-on bs (add1 i) to)) => (lambda (next) (loop next n))]
         [(and header? (= c 95)) (put! 32 (add1 i))]         ; _
         [else (put! c (add1 i))])])))
;; After an = at the end of a line, spaces after it or not: where the next line begins.
(define (line-goes-on bs i to)
  (cond [(>= i to) to]
        [else (case (bytes-ref bs i)
                [(32 9 13) (line-goes-on bs (add1 i) to)]
                [(10) (add1 i)]
                [else #f])]))

;; ---- text -------------------------------------------------------------------------------------------

;; Those that systems know by another name.
(define other-names
  (hash "gb2312" "gb18030" "gbk" "gb18030" "ks_c_5601-1987" "cp949" "euc-kr" "cp949" "shift_jis" "cp932" "x-sjis" "cp932" "windows-31j" "cp932" "iso-8859-8-i" "iso-8859-8"
        "windows-874" "cp874" "tis-620" "cp874" "iso-8859-11" "cp874" "x-gbk" "gb18030" "unicode-1-1-utf-7" "utf-7"))
(define (bytes->text bs charset)
  (define name (string-downcase (string-trim (or charset "") #px"[\\s\"']+")))
  (cond
    [(member name '("" "utf-8" "utf8" "us-ascii" "ascii" "ansi_x3.4-1968" "unknown-8bit" "x-unknown" "iso-8859-1" "latin1" "windows-1252" "cp1252"))
     ;; programs say these without looking, and what is well formed UTF-8 is nothing else
     (if (bytes-utf-8-length bs) (bytes->string/utf-8 bs) (western bs))]
    [(and (regexp-match? #px"^[a-z0-9][a-z0-9._:-]{0,39}$" name) (bytes-open-converter (hash-ref other-names name name) "UTF-8"))
     => (lambda (converter) (begin0 (convert converter bs) (bytes-close-converter converter)))]
    [(bytes-utf-8-length bs) (bytes->string/utf-8 bs)]
    [else (western bs)]))
(define (convert converter bs)
  (define out (open-output-bytes))
  (let loop ([from 0])
    (when (< from (bytes-length bs))
      (define-values (made used status) (bytes-convert converter bs from))
      (write-bytes made out)
      (define next (+ from used))
      (case status
        [(complete) (void)]
        [(continues) (loop next)]
        [else (write-string "\uFFFD" out) (loop (add1 next))])))
  (define-values (last-ones _status) (bytes-convert-end converter))
  (write-bytes last-ones out)
  (bytes->string/utf-8 (get-output-bytes out) #\uFFFD))

;; Windows' Western code page, which is also what is meant by ISO 8859-1.
(define from-128 "\u20AC\uFFFD\u201A\u0192\u201E\u2026\u2020\u2021\u02C6\u2030\u0160\u2039\u0152\uFFFD\u017D\uFFFD\uFFFD\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u02DC\u2122\u0161\u203A\u0153\uFFFD\u017E\u0178")
(define (western bs)
  (define s (make-string (bytes-length bs)))
  (for ([b (in-bytes bs)] [i (in-naturals)]) (string-set! s i (if (<= 128 b 159) (string-ref from-128 (- b 128)) (integer->char b))))
  s)

;; ---- headers ----------------------------------------------------------------------------------------

(define word #px"=[?]([^?\\s]{1,80})[?]([bBqQ])[?]([^?]*)[?]=")
;; The space between two such words is no part of the text, and a letter can be cut in two by them: so those of one character set are put together first.
(define (decode-words s)
  (define places (regexp-match-positions* word s #:match-select values))
  (define out (open-output-string))
  (define (part p) (substring s (car p) (cdr p)))
  (define-values (last-charset held at)
    (for/fold ([charset #f] [held '()] [at 0]) ([m (in-list places)])
      (define-values (from to) (values (car (car m)) (cdr (car m))))
      (define its-charset (car (regexp-split #rx"[*]" (string-downcase (part (cadr m))))))      ; a language can stand after it
      (define bs (string->bytes/utf-8 (part (cadddr m))))
      (define its (if (string-ci=? (part (caddr m)) "b") (decode-base64 bs 0 (bytes-length bs)) (decode-quoted bs 0 (bytes-length bs) #:header? #t)))
      (define between (substring s at from))
      (define next? (and charset (regexp-match? #px"^\\s*$" between)))
      (cond
        [(and next? (string=? charset its-charset)) (values charset (cons its held) to)]
        [else
         (flush! out charset held)
         (unless next? (write-string between out))
         (values its-charset (list its) to)])))
  (flush! out last-charset held)
  (write-string s out at)
  (get-output-string out))
(define (flush! out charset held) (when charset (write-string (bytes->text (apply bytes-append (reverse held)) charset) out)))

(define longest-structured 20000)
(define parameter #px";\\s*([^\\s=;\"]+)\\s*=\\s*(?:\"((?:[^\"\\\\]|\\\\.)*)\"|([^;\\s]*))")
(define (parse-parameters header)
  (define s (if (> (string-length header) longest-structured) (substring header 0 longest-structured) header))
  (define given
    (for/list ([m (in-list (regexp-match* parameter s #:match-select cdr))])
      (cons (string-downcase (car m)) (if (cadr m) (regexp-replace* #rx"\\\\(.)" (cadr m) "\\1") (caddr m)))))
  ;; name*=utf-8''a%20b, and name*0=, name*1*= for one in pieces
  (define pieces
    (for/fold ([h (hash)]) ([g (in-list given)])
      (define m (regexp-match #px"^([^*]+)[*](?:([0-9]{1,3})([*])?)?$" (car g)))
      (if m
          (hash-update h (cadr m) (lambda (all) (cons (list (string->number (or (caddr m) "0")) (or (not (caddr m)) (and (cadddr m) #t)) (cdr g)) all)) '())
          h)))
  (define plain (for/fold ([h (hash)]) ([g (in-list given)] #:unless (or (regexp-match? #rx"[*]" (car g)) (hash-has-key? h (car g)))) (hash-set h (car g) (decode-words (cdr g)))))
  (values (string-downcase (string-trim (car (regexp-match #rx"^[^;]*" s))))
          (for/fold ([h plain]) ([(name all) (in-hash pieces)]) (hash-set h name (put-together (sort all < #:key car))))))
(define (put-together pieces)
  (define m (and (cadr (car pieces)) (regexp-match #rx"^([^']*)'[^']*'(.*)$" (caddr (car pieces)))))
  (define (raw p s) (let ([bs (string->bytes/utf-8 s)]) (if (cadr p) (decode-quoted bs 0 (bytes-length bs) #:header? #f #:sign 37) bs)))      ; %
  (bytes->text (apply bytes-append (raw (car pieces) (if m (caddr m) (caddr (car pieces)))) (for/list ([p (in-list (cdr pieces))]) (raw p (caddr p))))
               (and m (cadr m))))
