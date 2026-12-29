#lang racket/base
;; Stands in for a model's service: a server on this computer that gives the answers it was told to, one for each request, and keeps what it was sent.
(require json net/head racket/match racket/string racket/tcp)
(provide with-server events)

;; An answer is (list code headers body): the body is bytes. Or it is a procedure that gives that, for the json that was sent. proc: is given the address and a procedure that gives the requests so far, oldest first, each
;; (list path headers json).
(define (with-server answers proc)
  (define custodian (make-custodian))
  (define got '())
  (define address
    (parameterize ([current-custodian custodian])
      (define listener (tcp-listen 0 8 #t "127.0.0.1"))
      (define-values (_a port _b _c) (tcp-addresses listener #t))
      (void
       (thread
        (lambda ()
          (for ([answer (in-list answers)])
            (define-values (in out) (tcp-accept listener))
            (match-define (list _ path) (regexp-match #rx"^[A-Z]+ ([^ ]+)" (read-line in 'any)))
            ;; as net/head has them: each line with its end, and an empty one last
            (define headers (string-append (string-append* (for/list ([l (in-producer (lambda () (read-line in 'any)) (lambda (l) (or (eof-object? l) (string=? l ""))))]) (string-append l "\r\n"))) "\r\n"))
            (define size (string->number (or (extract-field "content-length" headers) "0")))
            (define sent (if (zero? size) #f (bytes->jsexpr (read-bytes size in))))
            (set! got (append got (list (list path headers sent))))
            (match-define (list code more body) (if (procedure? answer) (answer sent) answer))
            (fprintf out "HTTP/1.1 ~a Said\r\nConnection: close\r\n" code)
            (for ([h (in-list more)]) (fprintf out "~a\r\n" h))
            (write-string "\r\n" out)
            (write-bytes body out)
            (close-output-port out)
            (close-input-port in)))))
      (format "http://127.0.0.1:~a/v1" port)))
  (dynamic-wind void (lambda () (proc address (lambda () got))) (lambda () (custodian-shutdown-all custodian))))

;; An answer whose events have these data.
(define (events . data)
  (list 200 '("Content-Type: text/event-stream")
        (apply bytes-append (for/list ([d (in-list data)]) (bytes-append #"event: x\ndata: " (if (bytes? d) d (jsexpr->bytes d)) #"\n\n")))))
