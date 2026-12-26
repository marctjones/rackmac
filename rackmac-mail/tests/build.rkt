#lang racket/base
;; Makes Outlook messages for tests, as [MS-OXMSG] says. None is a real one.
(require "../../rackmac-compound/main.rkt")
(provide message-file message-parts wide attached-file attached-message person-of)

(define (wide s) (let ([c (bytes-open-converter "UTF-8" "UTF-16LE")]) (let-values ([(bs _n _s) (bytes-convert c (string->bytes/utf-8 s))]) bs)))
(define (hex4 n) (let ([s (string-upcase (number->string n 16))]) (string-append (make-string (- 4 (string-length s)) #\0) s)))
(define (le n size) (integer->integer-bytes n size #f #f))
;; properties: (list number value): a string, bytes, (cons 'ansi bytes), (cons 'number n) or (cons 'time seconds). header: how many bytes the table begins with.
(define (storage properties header)
  (define-values (streams rows)
    (for/fold ([streams '()] [rows '()]) ([p (in-list properties)])
      (define-values (id v) (values (car p) (cadr p)))
      (define (stream type content) (values (cons (cons (format "__substg1.0_~a~a" (hex4 id) type) content) streams) rows))
      (define (row type content) (values streams (cons (bytes-append (le type 2) (le id 2) (le 6 4) content) rows)))
      (cond [(string? v) (stream "001F" (wide v))] [(bytes? v) (stream "0102" v)]
            [else (case (car v)
                    [(ansi) (stream "001E" (cdr v))]
                    [(number) (row 3 (bytes-append (le (cdr v) 4) (make-bytes 4)))]
                    [(time) (row 64 (le (* 10000000 (+ (cdr v) 11644473600)) 8))])])))
  (cons (cons "__properties_version1.0" (apply bytes-append (make-bytes header) rows)) streams))
(define (message-parts properties others #:header [header 32]) (append (storage properties header) others))
(define (message-file properties . others) (write-compound (message-parts properties others)))
(define (person-of n kind name address #:type [type "SMTP"])
  (cons (format "__recip_version1.0_#0000000~a" n) (storage (list (list #x0C15 (cons 'number kind)) (list #x3001 name) (list #x3002 type) (list #x3003 address)) 8)))
(define (attached-file n name content . more) (cons (format "__attach_version1.0_#0000000~a" n) (storage (list* (list #x3707 name) (list #x3701 content) more) 8)))
(define (attached-message n properties . others)
  (cons (format "__attach_version1.0_#0000000~a" n) (cons (cons "__substg1.0_3701000D" (message-parts properties others #:header 24)) (storage (list (list #x3705 '(number . 5))) 8))))
