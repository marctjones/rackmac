#lang racket/base
;; One request over HTTP whose answer comes piece by piece, as server-sent events. TLS with the name of the host checked; plain HTTP only to this computer;
;; no redirect is followed, since one would take the text and the key to where the person did not choose.
(require json (only-in racket/port read-bytes-line-evt) net/url (only-in net/url-connect current-https-protocol) openssl racket/list racket/string)
(provide address-problem on-this-computer? post-for-events get-json)

(define (parsed address) (with-handlers ([exn:fail? (lambda (_) #f)]) (string->url address)))
(define (loopback? host)
  (and host (or (member (string-downcase host) '("localhost" "::1" "[::1]")) (regexp-match? #px"^127\\.\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}$" host)) #t))
(define (on-this-computer? address) (let ([u (parsed address)]) (and u (loopback? (url-host u)))))

;; Why nothing can be sent there, or #f.
(define (address-problem address)
  (define u (parsed address))
  (cond [(not (and u (url-host u) (non-empty-string? (url-host u)) (member (url-scheme u) '("http" "https")))) "The address has to begin with https://, or with http:// for a program on this computer."]
        [(url-user u) "The address may not have a name or a password in it."]
        [(or (url-fragment u) (pair? (url-query u))) "The address may not have ? or # in it."]
        [(and (equal? (url-scheme u) "http") (not (loopback? (url-host u)))) "Only a program on this computer may be reached without encryption. Use an address that begins with https://."]
        [else #f]))

(define (fail text . arguments) (raise-user-error (apply format text arguments)))
(define (host-of address) (url-host (parsed address)))

;; What a proxy is set up for is the way out of this computer.
(define (send address path method headers body)
  (define problem (address-problem address))
  (when problem (fail "~a" problem))
  (define-values (status answer-headers in)
    (with-handlers ([exn:fail? (lambda (e)
                                 (if (on-this-computer? address)
                                     (fail "No program answered at ~a. Is it running?" address)
                                     (fail "~a could not be reached: ~a" (host-of address) (first (string-split (exn-message e) "\n")))))])
      (parameterize ([current-https-protocol (ssl-secure-client-context)]
                     [current-proxy-servers (if (on-this-computer? address) '() (current-proxy-servers))])
        (http-sendrecv/url (string->url (string-append (string-trim address "/" #:left? #f) path)) #:method method #:headers headers #:data body))))
  (values (string->number (bytes->string/latin-1 (cadr (regexp-match #rx#"^[^ ]+ ([0-9]+)" status)))) answer-headers in))

(define (header headers name)
  (for/or ([h (in-list headers)])
    (define m (regexp-match (byte-regexp (bytes-append #"^(?i:" name #"):[ ]*(.*)$")) h))
    (and m (bytes->string/utf-8 (cadr m) #\?))))

(define most-error-bytes 20000)
(define (explain address code in)
  (define sent (let ([b (read-bytes most-error-bytes in)]) (if (eof-object? b) #"" b)))
  (define its-words
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (define e (hash-ref (bytes->jsexpr sent) 'error #f))
      (cond [(string? e) e] [(hash? e) (hash-ref e 'message #f)] [else #f])))
  (define where (host-of address))
  (fail "~a~a"
        (case code
          [(401 403) (format "~a did not accept the key." where)]
          [(404) (format "~a does not have this model, or the address is wrong." where)]
          [(429) (format "~a says that too much was asked of it for now." where)]
          [else (format "~a refused the request (~a)." where code)])
        (if (string? its-words) (format " It said: ~a" its-words) "")))

;; Seconds to wait before another try, or #f when another would not help.
(define tries 3)
(define (pause-after code headers n)
  (and (or (memv code '(408 429)) (<= 500 code 599)) (< n tries)
       (let ([asked (string->number (or (header headers #"retry-after") ""))])
         (cond [(not asked) (expt 2 (sub1 n))] [(<= 0 asked 60) asked] [else #f]))))

;; heard: is given the data of each event, as JSON, on this thread. Whoever ends the thread's custodian ends the request. Nothing is sent again once a part of
;; the answer has come.
(define (post-for-events address path headers body heard)
  (define sent (jsexpr->bytes body))
  (let try ([n 1])
    (define-values (code answer-headers in) (send address path #"POST" (list* "Content-Type: application/json" "Accept: text/event-stream" headers) sent))
    (cond [(= code 200) (read-events (host-of address) in heard) (close-input-port in)]
          [(pause-after code answer-headers n) => (lambda (seconds) (close-input-port in) (sleep seconds) (try (add1 n)))]
          [else (explain address code in)])))

(define (get-json address path headers)
  (define-values (code _headers in) (send address path #"GET" headers #f))
  (begin0 (if (= code 200) (read-json in) (explain address code in)) (close-input-port in)))

;; A model on this computer can take minutes to read a long text before its first word.
(define most-silence 600)
(define (read-events host in heard)
  (let loop ([data '()])
    (define line (sync/timeout most-silence (read-bytes-line-evt in 'any)))
    (define (tell!)
      (define text (apply bytes-append (add-between (reverse data) #"\n")))
      (unless (member text '(#"" #"[DONE]"))
        (heard (with-handlers ([exn:fail:read? (lambda (_) (fail "~a sent what cannot be read." host))]) (bytes->jsexpr text)))))
    (cond [(not line) (fail "~a sent nothing for ten minutes." host)]
          [(eof-object? line) (tell!)]
          [(equal? line #"") (tell!) (loop '())]
          [(regexp-match #rx#"^data: ?(.*)$" line) => (lambda (m) (loop (cons (cadr m) data)))]
          [else (loop data)])))
