#lang racket/base
;; A kind that keeps its file: what is read is given back as it was until it changes, and a file that cannot be shown says why.
(require rackunit racket/list "../main.rkt" "../part/text.rkt")

(define (doc s) (make-document (string->rope s)))
(define kept     ; what is after the last + of its file
  (make-document-kind 'kept #:value/c document? #:keeps-file? #t #:round-trip 'lossy
                      #:decode (lambda (bytes #:source [_ #f]) (if (equal? bytes #"locked") "It is locked." (doc (last (regexp-split #rx"[+]" (bytes->string/utf-8 bytes))))))
                      #:encode (lambda (v file) (bytes-append (or file #"new") #"+" (rope->bytes (document-text v))))
                      #:empty (lambda () (doc "")) #:examples (list (doc "")) #:doc "For this test."))

(test-case "unchanged, and changed back, it is the file's own bytes"
  (define-values (value from) (read-document kept #"one" #f))
  (check-equal? (document->bytes kept value from) #"one")
  (check-equal? (document->bytes kept (doc "one") from) #"one")
  (check-equal? (document->bytes kept (doc "two") from) #"one+two" "encode gets the file")
  (check-equal? (document->bytes kept (doc "two") #f) #"new+two"))
(test-case "why it cannot be shown"
  (check-exn #rx"^It is locked[.]$" (lambda () (read-document kept #"locked" #f))))
