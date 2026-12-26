#lang racket/base
;; What is in a file of Numbers, Pages or Keynote: racket rackmac-iwork/dump.rkt FILE [NUMBER]. Its objects by type; or one object, field by field. A field of
;; bytes shows as a text, or as the message that it may be: the file does not say which.
(require racket/file racket/list racket/string "main.rkt")
(define (text? b) (for/and ([c (in-string (bytes->string/utf-8 b #\nul))]) (or (char-graphic? c) (char-whitespace? c))))
(define (shows m indent)
  (for ([f (in-list (message-fields m))])
    (define v (cdr f))
    (cond
      [(number? v) (printf "~a~a: ~a\n" indent (car f) v)]
      [(text? v) (printf "~a~a: ~s\n" indent (car f) (bytes->string/utf-8 v))]
      [else (define its (read-message v))
            (printf "~a~a: ~a bytes\n" indent (car f) (bytes-length v))
            (when (< (string-length indent) 40) (shows its (string-append indent "  ")))])))
(module+ main
  (define said (current-command-line-arguments))
  (define k (open-iwork (file->bytes (vector-ref said 0))))
  (cond
    [(> (vector-length said) 1) (shows (object k (string->number (vector-ref said 1))) "")]
    [else
     (printf "~a\n" (iwork-program k))
     (for ([g (in-list (sort (group-by (lambda (n) (object-type k n)) (sort (iwork-numbers k) <)) < #:key (lambda (g) (object-type k (car g)))))])
       (printf "type ~a: ~a~a\n" (object-type k (car g)) (string-join (map number->string (take g (min 12 (length g)))) " ") (if (> (length g) 12) (format " and ~a more" (- (length g) 12)) "")))]))
