#lang racket/base
;; An SVG file's bytes as a tree of elements. It is a stranger's file: nothing is fetched for its document type. The names that one declares for plain words,
;; as Illustrator does for its styles, are put in once, within a bound; none can stand for markup or for another name. xml.rkt has the bounds on size, number and nesting.
(require racket/contract/base racket/list racket/match racket/string (only-in "../rackmac-docx/xml.rkt" bytes->xdoc x x? x-attrs x-kids x-name xdoc-root))
(provide
 (contract-out
  [looks-like-svg? (-> bytes? boolean?)]           ; from its beginning
  [read-tree (-> bytes? node?)]                    ; exn:fail:user says why not
  ;; name: without the file's prefix for SVG, or #f for an element of something else. attrs: names without a prefix too, so xlink:href is href. kids: nodes and strings.
  [struct node ([name (or/c #f string?)] [attrs (hash/c symbol? string? #:immutable #t #:flat? #t)] [kids list?])]
  [node-attr (->* (node? symbol?) (any/c) any/c)]
  [node-elements (-> node? (listof node?))]
  [node-text (-> node? string?)]))

(struct node (name attrs kids))
(define (node-attr n name [usual #f]) (hash-ref (node-attrs n) name usual))
(define (node-elements n) (filter node? (node-kids n)))
(define (node-text n) (string-append* (for/list ([k (in-list (node-kids n))]) (if (string? k) k (node-text k)))))

(define most-bytes (* 32 1024 1024))
;; What may come before the first element: a mark for the encoding, declarations, comments and a document type, which can have others inside it.
(define (skip-prolog bs)
  (define n (bytes-length bs))
  (define (after rx at) (let ([m (regexp-match-positions rx bs at)]) (if m (cdar m) n)))
  (let skip ([at (if (regexp-match? #rx#"^\357\273\277" bs) 3 0)])
    (define (is? start) (let ([end (+ at (bytes-length start))]) (and (<= end n) (equal? (subbytes bs at end) start))))
    (cond
      [(>= at n) n]
      [(memv (bytes-ref bs at) '(9 10 13 32)) (skip (add1 at))]
      [(is? #"<!--") (skip (after #rx#"-->" at))]
      [(is? #"<?") (skip (after #rx#"[?]>" at))]
      [(is? #"<!DOCTYPE") (skip (type-end bs at n after))]
      [else at])))
(define (type-end bs from n after)
  (let loop ([at (add1 from)] [depth 1])
    (cond
      [(>= at n) n]
      [(zero? depth) at]
      [else
       (case (integer->char (bytes-ref bs at))
         [(#\") (loop (after #rx#"\"" (add1 at)) depth)]
         [(#\') (loop (after #rx#"'" (add1 at)) depth)]
         [(#\<) (if (regexp-match? #rx#"^<!--" bs at) (loop (after #rx#"-->" at) depth) (loop (add1 at) (add1 depth)))]
         [(#\>) (loop (add1 at) (sub1 depth))]
         [else (loop (add1 at) depth)])])))

(define most-names 1000)
(define most-put-in 4000000)       ; bytes
(define (declared prolog)
  (for/hash ([m (in-list (regexp-match* #px#"<!ENTITY\\s+([A-Za-z_][-\\w.]*)\\s+(?:\"([^\"<&%]{0,20000})\"|'([^'<&%]{0,20000})')\\s*>" prolog #:match-select values))] [_ (in-range most-names)])
    (values (second m) (regexp-replaces (or (third m) (fourth m)) '([#rx#"\"" #"\\&quot;"] [#rx#"'" #"\\&#39;"])))))
(define (with-names body names)
  (cond
    [(hash-empty? names) body]
    [else
     (define left most-put-in)
     (regexp-replace* #px#"&([A-Za-z_][-\\w.]*);" body
                      (lambda (all name)
                        (define its (hash-ref names name #f))
                        (when its (set! left (- left (bytes-length its))))
                        (if (and its (>= left 0)) its all)))]))

(define svg-rx (byte-pregexp (string->bytes/latin-1 "^<(?:[A-Za-z_][-A-Za-z0-9_.]*:)?svg[\\s>/]")))

;; Bytes of UTF-8. Another encoding of two bytes says so at its start.
(define (as-utf-8 bs)
  (define (from name) (let-values ([(out _used _how) (bytes-convert (bytes-open-converter name "UTF-8") bs 2)]) out))
  (cond [(regexp-match? #rx#"^\376\377" bs) (from "UTF-16BE")] [(regexp-match? #rx#"^\377\376" bs) (from "UTF-16LE")] [else bs]))
;; The bytes in UTF-8, from the encoding that the file names, when this computer knows it.
(define (from-its-own bs said)
  (define name (if said (string-downcase (bytes->string/latin-1 (second said))) "utf-8"))
  (cond
    [(regexp-match? #rx"^utf-?(8|16)|^us-ascii$" name) bs]
    [(bytes-open-converter name "UTF-8")
     => (lambda (c)
          (define-values (out used _how) (bytes-convert c bs))
          (bytes-close-converter c)
          (if (= used (bytes-length bs)) out (string->bytes/utf-8 (bytes->string/latin-1 bs))))]
    [else (string->bytes/utf-8 (bytes->string/latin-1 bs))]))
(define (looks-like-svg? bs)
  (and (regexp-match? #rx#"^(?:\357\273\277|\376\377|\377\376|[ \t\r\n])*<|^\377\376|^\376\377" bs)
       (let ([its (as-utf-8 (if (> (bytes-length bs) 200000) (subbytes bs 0 200000) bs))])
         (regexp-match? svg-rx its (skip-prolog its)))))

(define (read-tree given)
  (when (> (bytes-length given) most-bytes) (raise-user-error "This drawing is too large to be shown."))
  (define bs (as-utf-8 given))
  (define start (skip-prolog bs))
  (unless (regexp-match? svg-rx bs start) (raise-user-error "This is not an SVG drawing."))
  (define body (with-names (subbytes bs start) (declared (subbytes bs 0 start))))
  (define root (xdoc-root (bytes->xdoc (from-its-own body (regexp-match #px#"^\\s*<[?]xml[^>]*encoding\\s*=\\s*[\"']([-A-Za-z0-9_.]+)" bs)))))
  (define prefix (let ([m (regexp-match #rx"^(.*:)svg$" (symbol->string (x-name root)))]) (if m (second m) "")))
  (define (own-name name)
    (define s (symbol->string name))
    (cond [(and (positive? (string-length prefix)) (string-prefix? s prefix)) (substring s (string-length prefix))]
          [(regexp-match? #rx":" s) #f]
          [(string=? prefix "") s]
          [else (string-append "other:" s)]))       ; as of a web page inside
  ;; links: the prefixes that stand for XLink's names here. xlink itself does so also where a file forgets to say it.
  (let as-node ([e root] [outer '("xlink" "xml")])
    (define links
      (for/fold ([links outer]) ([a (in-list (x-attrs e))] #:when (equal? (cdr a) "http://www.w3.org/1999/xlink"))
        (match (symbol->string (car a)) [(regexp #rx"^xmlns:(.+)$" (list _ prefix)) (cons prefix links)] [_ links])))
    (node (own-name (x-name e))
          (for/hash ([a (in-list (x-attrs e))])
            (define m (regexp-match #rx"^([^:]*):(.*)$" (symbol->string (car a))))
            (define plain (and m (or (member (second m) links) (regexp-match? #rx"^ns[0-9]*$" (second m))) (string->symbol (third m))))
            (values (if (and plain (not (assq plain (x-attrs e)))) plain (car a)) (cdr a)))
          (for/list ([k (in-list (x-kids e))] #:when (or (x? k) (string? k))) (if (x? k) (as-node k links) k)))))
