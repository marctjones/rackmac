#lang racket/base
;; JSON that is written back as it was read. Docling saves a document with Python's json.dumps, and what is not changed in it must come back byte for byte.
;; Racket's own reader keeps neither the order of an object's keys nor how a number is spelled, so this one does: the layout (indent or one line, the
;; separators, what follows the value) and the escapes are the file's, too.
;;
;; A value: a jobj, whose fields are (key . value) in the file's order; a list; a string; a jstr, which is a string as it is spelled in the file; a jnum, a number
;; as it is spelled; an exact integer or a flonum, for a number made here; #t, #f and 'null.
(require racket/contract/base racket/list racket/string)
(provide (struct-out jobj) (struct-out jstr) (struct-out jnum) (struct-out jdoc)
         (contract-out
          [bytes->jdoc (-> bytes? jdoc?)]                 ; or exn:fail:user, which says what is wrong and where
          [jdoc->bytes (-> jdoc? bytes?)]
          [jref (->* (any/c string?) (any/c) any/c)]      ; what a key of an object has; the default for any other value, too
          [jset (-> jobj? string? any/c jobj?)]           ; in its place, or as the last field
          [jset-after (-> jobj? string? (listof string?) any/c jobj?)]      ; a new field goes after the last of these that there is
          [jdrop (-> jobj? string? jobj?)]
          [jstring (->* (any/c) (any/c) any/c)]           ; the string that a value is, else the default
          [jinteger (->* (any/c) (any/c) any/c)]          ; the same of a whole number
          [jarray (-> any/c list?)]))                     ; the list that a value is, else none

(struct jobj (fields) #:transparent)
(struct jstr (raw) #:transparent)        ; bytes, between its quotation marks
(struct jnum (text) #:transparent)       ; bytes
;; indent: spaces for each level, or #f for a file on one line, with these separators. ascii?: other characters are escaped. trailing: what follows the value.
(struct jdoc (value indent item-separator key-separator ascii? trailing) #:transparent)

;; ---- values ------------------------------------------------------------------------------------------

(define (jref v key [default #f])
  (cond [(and (jobj? v) (assoc key (jobj-fields v))) => cdr]
        [else default]))
(define (jset o key value) (jset-after o key '() value))
(define (jset-after o key others value)
  (define fields (jobj-fields o))
  (define new (cons key value))
  (cond [(assoc key fields) (jobj (for/list ([f (in-list fields)]) (if (string=? (car f) key) new f)))]
        [else (define place (for/last ([f (in-list fields)] [i (in-naturals 1)] #:when (member (car f) others)) i))
              (define-values (before after) (split-at fields (or place (length fields))))
              (jobj (append before (list new) after))]))
(define (jdrop o key) (jobj (filter (lambda (f) (not (string=? (car f) key))) (jobj-fields o))))
(define (jstring v [default #f])
  (cond [(string? v) v] [(jstr? v) (unescaped (jstr-raw v))] [else default]))
(define (jinteger v [default #f])
  (define n (if (jnum? v) (string->number (bytes->string/latin-1 (jnum-text v)) 10) v))
  (cond [(exact-integer? n) n]
        [(and (flonum? n) (integer? n) (< (abs n) 1e15)) (inexact->exact n)]
        [else default]))
(define (jarray v) (if (list? v) v '()))

;; ---- reading -----------------------------------------------------------------------------------------

(define deepest 200)          ; Python's own reader stops at about 1000, and a document's tree is not nested in its file
(define long 4096)            ; bytes from which a string is kept as it is spelled: mostly a picture

(define (bytes->jdoc s)
  (define n (bytes-length s))
  (define ascii? (for/and ([b (in-bytes s)]) (< b 128)))
  (unless (or ascii? (bytes-utf-8-length s)) (raise-user-error "This is not JSON: it is not in UTF-8."))
  (define keys (make-hash))   ; the few names there are, once each
  (define i 0)
  (define (fail what) (raise-user-error (format "This is not JSON: ~a at byte ~a." what i)))
  (define (peek) (if (< i n) (bytes-ref s i) 0))
  (define (skip!) (when (and (< i n) (memv (bytes-ref s i) '(32 10 13 9))) (set! i (add1 i)) (skip!)))
  (define (expect! char) (if (= (peek) (char->integer char)) (set! i (add1 i)) (fail (format "~a is missing" char))))
  (define (word! w value)
    (define end (+ i (bytes-length w)))
    (unless (and (<= end n) (equal? (subbytes s i end) w)) (fail "something else"))
    (set! i end)
    value)

  (define (value! depth)
    (when (> depth deepest) (fail "too much inside each other"))
    (skip!)
    (case (integer->char (peek))
      [(#\{) (jobj (items! #\} (lambda () (skip!) (define key (key!)) (skip!) (expect! #\:) (cons key (value! (add1 depth))))))]
      [(#\[) (items! #\] (lambda () (value! (add1 depth))))]
      [(#\") (string!)]
      [(#\t) (word! #"true" #t)]
      [(#\f) (word! #"false" #f)]
      [(#\n) (word! #"null" 'null)]
      [(#\N) (word! #"NaN" (jnum #"NaN"))]              ; Python writes these three
      [(#\I) (word! #"Infinity" (jnum #"Infinity"))]
      [else (number!)]))
  (define (items! close item!)
    (set! i (add1 i))
    (skip!)
    (cond
      [(= (peek) (char->integer close)) (set! i (add1 i)) '()]
      [else (let loop ([items (list (item!))])
              (skip!)
              (cond [(= (peek) 44) (set! i (add1 i)) (loop (cons (item!) items))]
                    [else (expect! close) (reverse items)]))]))
  (define (number!)
    (define m (or (regexp-match-positions #px#"^-?(?:Infinity|(?:0|[1-9][0-9]*)(?:[.][0-9]+)?(?:[eE][+-]?[0-9]+)?)" s i) (fail "something else")))
    (define text (subbytes s i (cdar m)))
    (set! i (cdar m))
    (jnum text))
  ;; The bytes of a string, without its quotation marks; `i` comes after it.
  (define (raw!)
    (expect! #\")
    (define from i)
    (let loop ()
      (define b (if (< i n) (bytes-ref s i) (fail "a string without an end")))
      (cond [(= b 34) (void)]
            [(= b 92) (set! i (+ i 2)) (loop)]
            [else (set! i (add1 i)) (loop)]))
    (define raw (subbytes s from i))
    (set! i (add1 i))
    raw)
  (define (key!) (let ([raw (raw!)]) (hash-ref! keys raw (lambda () (string->immutable-string (unescaped raw))))))
  (define (string!)
    (define raw (raw!))
    (cond [(>= (bytes-length raw) long) (jstr raw)]
          [(for/and ([b (in-bytes raw)]) (and (<= 32 b 126) (not (= b 92)))) (bytes->string/latin-1 raw)]
          [else (define words (unescaped raw))
                (if (equal? (escaped words ascii?) raw) words (jstr raw))]))

  (define v (value! 0))
  (define end i)
  (skip!)
  (when (< i n) (fail "something after the end"))
  (define-values (indent item-separator key-separator) (layout s))
  (jdoc v indent item-separator key-separator ascii? (subbytes s end)))

;; json.dumps writes a line break after the first bracket when it indents, or else all on one line.
(define (layout s)
  (define indented (regexp-match #px#"^\\s*[\\[{]\n( *)" s))
  (define (space-after rx) (let ([m (regexp-match rx s)]) (if m (cadr m) #" ")))
  (if indented
      (values (bytes-length (cadr indented)) #"," #": ")
      (values #f (bytes-append #"," (space-after #px#"[}\\]\"0-9el],( ?)[\"\\[{0-9tfn-]")) (bytes-append #":" (space-after #px#"\":( ?)[\"\\[{0-9tfn-]")))))

(define (unescaped raw)
  (define words
    (if (for/and ([b (in-bytes raw)]) (not (= b 92)))
        raw
        (regexp-replace* #rx#"(\\\\u[dD][89abAB]..)(\\\\u[dD][c-fC-F]..)|\\\\u(....)|\\\\(.)" raw
                         (lambda (all high low one short)
                           (define (code b from) (or (string->number (bytes->string/latin-1 (subbytes b from (+ from 4))) 16) #xFFFD))
                           (define (utf-8 c) (string->bytes/utf-8 (string (if (or (<= #xD800 c #xDFFF) (> c #x10FFFF)) #\uFFFD (integer->char c)))))
                           (cond [high (utf-8 (+ #x10000 (* (- (code high 2) #xD800) #x400) (- (code low 2) #xDC00)))]
                                 [one (utf-8 (code one 0))]
                                 [else (case short [(#"n") #"\n"] [(#"t") #"\t"] [(#"r") #"\r"] [(#"b") #"\b"] [(#"f") #"\f"] [else short])])))))
  (bytes->string/utf-8 words #\uFFFD))

;; ---- writing -----------------------------------------------------------------------------------------

(define (jdoc->bytes d)
  (define out (open-output-bytes))
  (define indent (jdoc-indent d))
  (define ascii? (jdoc-ascii? d))
  (define (line! level) (when indent (write-char #\newline out) (write-string (make-string (* indent level) #\space) out)))
  (define (string! s) (write-char #\" out) (write-bytes (escaped s ascii?) out) (write-char #\" out))
  (define (items! open close items level item!)
    (write-string open out)
    (for ([x (in-list items)] [k (in-naturals)])
      (when (> k 0) (write-bytes (jdoc-item-separator d) out))
      (line! (add1 level))
      (item! x))
    (unless (null? items) (line! level))
    (write-string close out))
  (define (value! v level)
    (cond
      [(jobj? v) (items! "{" "}" (jobj-fields v) level (lambda (f) (string! (car f)) (write-bytes (jdoc-key-separator d) out) (value! (cdr f) (add1 level))))]
      [(list? v) (items! "[" "]" v level (lambda (x) (value! x (add1 level))))]
      [(string? v) (string! v)]
      [(jstr? v) (write-char #\" out) (write-bytes (jstr-raw v) out) (write-char #\" out)]
      [(jnum? v) (write-bytes (jnum-text v) out)]
      [(or (exact-integer? v) (flonum? v)) (write v out)]
      [(boolean? v) (write-string (if v "true" "false") out)]
      [(eq? v 'null) (write-string "null" out)]
      [else (raise-argument-error 'jdoc->bytes "a JSON value" v)]))
  (value! (jdoc-value d) 0)
  (write-bytes (jdoc-trailing d) out)
  (get-output-bytes out))

;; As Python does it.
(define (escaped s ascii?)
  (define (u code) (string-append "\\u" (~hex code)))
  (define (spelled one)
    (define c (string-ref one 0))
    (define code (char->integer c))
    (case c
      [(#\") "\\\""] [(#\\) "\\\\"] [(#\newline) "\\n"] [(#\return) "\\r"] [(#\tab) "\\t"] [(#\backspace) "\\b"] [(#\page) "\\f"]
      [else (if (> code #xFFFF)
                (let ([v (- code #x10000)]) (string-append (u (+ #xD800 (quotient v #x400))) (u (+ #xDC00 (remainder v #x400)))))
                (u code))]))
  (string->bytes/utf-8 (regexp-replace* (if ascii? #px"[^ !#-\\[\\]-~]" #px"[\"\\\\\u0001-\u001F]|\u0000") s spelled)))
(define (~hex code) (let ([h (number->string code 16)]) (string-append (make-string (- 4 (string-length h)) #\0) h)))
