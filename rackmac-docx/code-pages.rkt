#lang racket/base
;; The encodings that Windows names by a number, and the character sets that its fonts are asked for by.
(require racket/contract/base)
(provide
 (contract-out
  [code-page-of (-> exact-integer? (or/c #f exact-integer? 'symbol))]          ; of a character set. #f: that of the file
  [decode (-> bytes? (or/c exact-integer? 'symbol) (or/c #f string?))]))       ; #f: there is no such encoding here

(define (code-page-of charset)
  (case charset
    [(0) 1252] [(2) 'symbol] [(77) 10000] [(78) 10001] [(128) 932] [(129) 949] [(130) 1361] [(134) 936] [(136) 950] [(161) 1253] [(162) 1254] [(163) 1258] [(177) 1255] [(178) 1256] [(186) 1257]
    [(204) 1251] [(222) 874] [(238) 1250] [(254) 437] [(255) 850] [else #f]))
(define (names-of page)
  (case page
    [(10000) '("MACINTOSH" "MACROMAN")] [(10001) '("SHIFT_JIS")] [(932) '("CP932" "SHIFT_JIS")] [(936) '("CP936" "GBK" "GB18030")] [(65001) '("UTF-8")] [(1361) '("CP1361" "JOHAB")]
    [(28591 819) '("ISO-8859-1")] [(20127) '("CP1252")] [else (list (format "CP~a" page) (format "WINDOWS-~a" page) (format "IBM~a" page))]))
(define (converter-of page) (for/or ([name (in-list (names-of page))]) (bytes-open-converter name "UTF-8")))
(define two-byte-pages '(932 936 949 950 1361 10001 65001))

(define tables (make-hasheqv))         ; page -> a letter for each byte, or #f
(define (table-of page)
  (hash-ref! tables page
             (lambda ()
               (define c (converter-of page))
               (and c
                    (begin0
                      (for/vector #:length 256 ([b (in-range 256)])
                        (define-values (out used status) (bytes-convert c (bytes b)))
                        (define s (and (eq? status 'complete) (bytes->string/utf-8 out #\uFFFD)))
                        ;; a byte that means nothing is that control letter, as Windows has it
                        (if (and s (= (string-length s) 1)) (string-ref s 0) (integer->char b)))
                      (bytes-close-converter c))))))
(define (decode bs page)
  (cond
    ;; a font of signs has them in a place of their own
    [(eq? page 'symbol) (build-string (bytes-length bs) (lambda (i) (let ([b (bytes-ref bs i)]) (integer->char (if (< b 33) b (+ #xF000 b))))))]
    [(memv page two-byte-pages) (define c (converter-of page)) (and c (begin0 (converted c bs) (bytes-close-converter c)))]
    [(table-of page) => (lambda (t) (build-string (bytes-length bs) (lambda (i) (vector-ref t (bytes-ref bs i)))))]
    [else #f]))
(define (converted c bs)
  (define out (open-output-string))
  (let loop ([from 0])
    (when (< from (bytes-length bs))
      (define-values (made used status) (bytes-convert c bs from))
      (write-string (bytes->string/utf-8 made #\uFFFD) out)
      (unless (eq? status 'complete) (write-char #\uFFFD out) (bytes-convert-end c))
      (loop (+ from used (if (eq? status 'complete) 0 1)))))
  (get-output-string out))
