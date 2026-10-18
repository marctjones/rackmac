#lang racket/base
;; Lossless JSON for Docling documents (docs/DOCLING-MODE-DESIGN.md). Docling saves a document
;; with Python's json.dumps (indent=2, ensure_ascii by default, no trailing newline), and opening
;; a file and saving it unchanged must give back the same bytes. `read-json` keeps neither the
;; order of an object's keys nor a number's spelling, so this module reads and writes its own:
;; objects keep their keys in file order, numbers keep their source text, strings are escaped
;; the way Python escapes them in the file's own style (\uXXXX for non-ASCII, or raw), and the
;; layout (indent width or compact separators, trailing whitespace) is the file's. Pure (no GUI).
;;
;; Values: an object is a `jobj` (its fields a list of (key . value) pairs, in order), an array a
;; list, a string a string, a number a `jnum` (value and source text; plain Racket numbers are
;; written too), true and false #t and #f, null 'null. A `jdoc` is a value plus its layout.
(require racket/string racket/list)
(provide (struct-out jobj) (struct-out jnum) (struct-out jdoc) (struct-out exn:fail:json-syntax)
         string->jdoc jdoc->string json-value->string
         jref jref* jset jnumber python-float->string)

(struct jobj (fields) #:transparent)
(struct jnum (value text) #:transparent)
;; indent: spaces per level, or #f for a one-line file whose separators are item-sep/key-sep.
(struct jdoc (value indent item-sep key-sep ascii? trailing) #:transparent)
(struct exn:fail:json-syntax exn:fail ())

;; ---- access ---------------------------------------------------------------------------------

(define (jref obj key [default #f])
  (cond
    [(and (jobj? obj) (assoc key (jobj-fields obj))) => cdr]
    [else default]))

;; Follows a path of keys (strings) and indices (naturals); #f as soon as one is missing.
(define (jref* v . path)
  (for/fold ([v v]) ([k (in-list path)])
    (cond
      [(not v) #f]
      [(string? k) (jref v k #f)]
      [(and (list? v) (exact-nonnegative-integer? k) (< k (length v))) (list-ref v k)]
      [else #f])))

;; A copy with `key` set to `val`: in place if present, else appended.
(define (jset obj key val)
  (define fields (jobj-fields obj))
  (jobj (if (assoc key fields)
            (for/list ([f (in-list fields)]) (if (equal? (car f) key) (cons key val) f))
            (append fields (list (cons key val))))))

;; A number's value whether it was read (a jnum) or made here (a Racket number); else #f.
(define (jnumber v)
  (cond [(jnum? v) (jnum-value v)] [(number? v) v] [else #f]))

;; ---- reading --------------------------------------------------------------------------------

(define (string->jdoc s)
  (define n (string-length s))
  (define i 0)
  (define ascii? (not (for/or ([c (in-string s)]) (> (char->integer c) 127))))
  (define (fail msg)
    (raise (exn:fail:json-syntax (format "Not valid JSON: ~a at character ~a." msg i)
                                 (current-continuation-marks))))
  (define (ws? c) (memv c '(#\space #\tab #\newline #\return)))
  (define (skip-ws!) (let loop () (when (and (< i n) (ws? (string-ref s i))) (set! i (add1 i)) (loop))))
  (define (expect! c)
    (unless (and (< i n) (char=? (string-ref s i) c)) (fail (format "expected ~a" c)))
    (set! i (add1 i)))
  (define (at? str)
    (and (<= (+ i (string-length str)) n) (string=? (substring s i (+ i (string-length str))) str)))

  (define (value)
    (skip-ws!)
    (when (>= i n) (fail "unexpected end"))
    (define c (string-ref s i))
    (cond
      [(char=? c #\{) (object)]
      [(char=? c #\[) (array)]
      [(char=? c #\") (str)]
      [(at? "true") (set! i (+ i 4)) #t]
      [(at? "false") (set! i (+ i 5)) #f]
      [(at? "null") (set! i (+ i 4)) 'null]
      [(at? "NaN") (set! i (+ i 3)) (jnum +nan.0 "NaN")]                  ; Python's allow_nan
      [(at? "Infinity") (set! i (+ i 8)) (jnum +inf.0 "Infinity")]
      [(at? "-Infinity") (set! i (+ i 9)) (jnum -inf.0 "-Infinity")]
      [(or (char=? c #\-) (char-numeric? c)) (number)]
      [else (fail (format "unexpected ~s" c))]))

  (define (object)
    (set! i (add1 i))
    (skip-ws!)
    (cond
      [(and (< i n) (char=? (string-ref s i) #\})) (set! i (add1 i)) (jobj '())]
      [else
       (let loop ([acc '()])
         (skip-ws!)
         (unless (and (< i n) (char=? (string-ref s i) #\")) (fail "expected a key"))
         (define k (str))
         (skip-ws!)
         (expect! #\:)
         (define v (value))
         (skip-ws!)
         (define acc* (cons (cons k v) acc))
         (cond
           [(and (< i n) (char=? (string-ref s i) #\,)) (set! i (add1 i)) (loop acc*)]
           [else (expect! #\}) (jobj (reverse acc*))]))]))

  (define (array)
    (set! i (add1 i))
    (skip-ws!)
    (cond
      [(and (< i n) (char=? (string-ref s i) #\])) (set! i (add1 i)) '()]
      [else
       (let loop ([acc '()])
         (define v (value))
         (skip-ws!)
         (define acc* (cons v acc))
         (cond
           [(and (< i n) (char=? (string-ref s i) #\,)) (set! i (add1 i)) (loop acc*)]
           [else (expect! #\]) (reverse acc*)]))]))

  (define (number)
    (define start i)
    (let loop () (when (and (< i n) (memv (string-ref s i) number-chars)) (set! i (add1 i)) (loop)))
    (define text (substring s start i))
    (define v (and (regexp-match? json-number-rx text) (string->number text 10)))
    (unless v (fail (format "bad number ~s" text)))
    (jnum v text))

  (define (hex4)
    (unless (<= (+ i 4) n) (fail "short \\u escape"))
    (define v (string->number (substring s i (+ i 4)) 16))
    (unless v (fail "bad \\u escape"))
    (set! i (+ i 4))
    v)

  (define (str)
    (define start i)
    (define special? #f)               ; an escape, a control or a non-ASCII character was seen
    (set! i (add1 i))
    (define out (open-output-string))
    (let loop ()
      (when (>= i n) (fail "unterminated string"))
      ;; copy the run up to the next quote or backslash in one go
      (define stop
        (let scan ([j i])
          (cond
            [(>= j n) j]
            [else
             (define c (string-ref s j))
             (cond
               [(or (char=? c #\") (char=? c #\\)) j]
               [else (unless (<= 32 (char->integer c) 126) (set! special? #t)) (scan (add1 j))])])))
      (write-string s out i stop)
      (set! i stop)
      (when (>= i n) (fail "unterminated string"))
      (define c (string-ref s i))
      (set! i (add1 i))
      (unless (char=? c #\")
        (set! special? #t)
        (when (>= i n) (fail "unterminated escape"))
        (define e (string-ref s i))
        (set! i (add1 i))
        (case e
          [(#\") (write-char #\" out)] [(#\\) (write-char #\\ out)] [(#\/) (write-char #\/ out)]
          [(#\b) (write-char #\backspace out)] [(#\f) (write-char #\page out)]
          [(#\n) (write-char #\newline out)] [(#\r) (write-char #\return out)] [(#\t) (write-char #\tab out)]
          [(#\u)
           (define u (hex4))
           (cond
             [(and (<= #xD800 u #xDBFF) (at? "\\u"))
              (set! i (+ i 2))
              (define lo (hex4))
              (if (<= #xDC00 lo #xDFFF)
                  (write-char (integer->char (+ #x10000 (* (- u #xD800) #x400) (- lo #xDC00))) out)
                  (begin (write-char replacement-char out) (write-char (lone lo) out)))]
             [else (write-char (lone u) out)])]
          [else (fail (format "bad escape \\~a" e))])
        (loop)))
    (define v (get-output-string out))
    ;; A string Python would spell differently (a file written in more than one pass, or not
    ;; by Python) keeps its own spelling, so it is written back as it was until it changes.
    (when special?
      (define raw (substring s start i))
      (define canonical (let ([o (open-output-string)]) (write-escaped v o ascii?) (get-output-string o)))
      (unless (string=? raw canonical) (hash-set! raw-strings v raw)))
    v)

  (define v (value))
  (define end i)
  (skip-ws!)
  (when (< i n) (fail "text after the value"))
  (define-values (indent item-sep key-sep) (detect-layout s))
  (jdoc v indent item-sep key-sep ascii? (substring s end)))

;; Strings read with a spelling other than Python's, by identity: an edited string is a new
;; string and is escaped afresh.
(define raw-strings (make-weak-hasheq))

(define number-chars (string->list "+-.0123456789eE"))
(define json-number-rx #px"^-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?$")
;; A lone surrogate cannot be a Racket char; it becomes U+FFFD.
(define replacement-char (integer->char #xFFFD))
(define (lone u) (if (<= #xD800 u #xDFFF) replacement-char (integer->char u)))

;; Python's json.dumps writes a newline right after the first bracket when it indents, and
;; indents the next line by the indent width; otherwise everything is on one line, with
;; ", " and ": " unless the writer chose other separators.
(define (detect-layout s)
  (define m (regexp-match #px"^\\s*[\\[{]\n( *)" s))
  (cond
    [m (values (string-length (cadr m)) "," ": ")]
    [else
     (define item (regexp-match #px"[}\\]\"0-9el],( ?)[\"\\[{0-9tfn-]" s))
     (define key (regexp-match #px"\":( ?)[\"\\[{0-9tfn-]" s))
     (values #f
             (string-append "," (if item (cadr item) " "))
             (string-append ":" (if key (cadr key) " ")))]))

;; ---- writing --------------------------------------------------------------------------------

(define (jdoc->string d)
  (string-append (json-value->string (jdoc-value d) #:indent (jdoc-indent d)
                                     #:item-sep (jdoc-item-sep d) #:key-sep (jdoc-key-sep d)
                                     #:ascii? (jdoc-ascii? d))
                 (jdoc-trailing d)))

(define (json-value->string v #:indent [indent 2] #:item-sep [item-sep ","] #:key-sep [key-sep ": "]
                            #:ascii? [ascii? #t])
  (define out (open-output-string))
  (define (newline-at level)
    (when indent
      (write-char #\newline out)
      (write-string (make-string (* indent level) #\space) out)))
  (define (write-v v level)
    (cond
      [(jobj? v)
       (define fields (jobj-fields v))
       (cond
         [(null? fields) (write-string "{}" out)]
         [else
          (write-char #\{ out)
          (for ([f (in-list fields)] [k (in-naturals)])
            (when (> k 0) (write-string item-sep out))
            (newline-at (add1 level))
            (write-str (car f) out ascii?)
            (write-string key-sep out)
            (write-v (cdr f) (add1 level)))
          (newline-at level)
          (write-char #\} out)])]
      [(list? v)
       (cond
         [(null? v) (write-string "[]" out)]
         [else
          (write-char #\[ out)
          (for ([x (in-list v)] [k (in-naturals)])
            (when (> k 0) (write-string item-sep out))
            (newline-at (add1 level))
            (write-v x (add1 level)))
          (newline-at level)
          (write-char #\] out)])]
      [(string? v) (write-str v out ascii?)]
      [(jnum? v) (write-string (jnum-text v) out)]
      [(exact-integer? v) (write-string (number->string v) out)]
      [(real? v) (write-string (python-float->string (exact->inexact v)) out)]
      [(eq? v #t) (write-string "true" out)]
      [(eq? v #f) (write-string "false" out)]
      [(eq? v 'null) (write-string "null" out)]
      [else (raise-argument-error 'json-value->string "a JSON value" v)]))
  (write-v v 0)
  (get-output-string out))

;; Python's escaping: quote, backslash and the named controls by name, other controls as
;; \u00xx, and with ensure_ascii everything outside space..tilde as \uxxxx (lowercase hex,
;; surrogate pairs above U+FFFF).
(define (write-str str out ascii?)
  (define raw (hash-ref raw-strings str #f))
  (if raw (write-string raw out) (write-escaped str out ascii?)))

(define (write-escaped str out ascii?)
  (write-char #\" out)
  (define n (string-length str))
  (let loop ([start 0] [j 0])
    (cond
      [(= j n) (write-string str out start j)]
      [else
       (define c (string-ref str j))
       (define code (char->integer c))
       (define esc
         (cond
           [(char=? c #\") "\\\""]
           [(char=? c #\\) "\\\\"]
           [(char=? c #\newline) "\\n"]
           [(char=? c #\return) "\\r"]
           [(char=? c #\tab) "\\t"]
           [(= code 8) "\\b"]
           [(= code 12) "\\f"]
           [(< code #x20) (u-escape code)]
           [(and ascii? (> code #x7e))
            (if (> code #xFFFF)
                (let ([v (- code #x10000)])
                  (string-append (u-escape (+ #xD800 (quotient v #x400)))
                                 (u-escape (+ #xDC00 (remainder v #x400)))))
                (u-escape code))]
           [else #f]))
       (cond
         [esc (write-string str out start j) (write-string esc out) (loop (add1 j) (add1 j))]
         [else (loop start (add1 j))])]))
  (write-char #\" out))

(define (u-escape code)
  (define h (number->string code 16))
  (string-append "\\u" (make-string (- 4 (string-length h)) #\0) h))

;; repr() of a Python float: the shortest digits that read back the same (Racket finds those
;; too), written fixed when the decimal exponent is in [-4, 16) and in scientific notation
;; with a signed, at least two-digit exponent otherwise ("1e-05", "1.2345678901234568e+17").
(define (python-float->string x)
  (cond
    [(eqv? x +inf.0) "Infinity"]
    [(eqv? x -inf.0) "-Infinity"]
    [(not (= x x)) "NaN"]
    [else
     (define neg? (or (< x 0) (eqv? x -0.0)))
     (define s (number->string (abs x)))
     (define-values (mant e)
       (let ([m (regexp-match #rx"^([0-9.]+)e([+-]?[0-9]+)$" s)])
         (if m (values (cadr m) (string->number (caddr m))) (values s 0))))
     (define parts (string-split mant "." #:trim? #f))
     (define int-part (car parts))
     (define frac-part (if (pair? (cdr parts)) (cadr parts) ""))
     (define all (string-append int-part frac-part))
     (define lead (let loop ([k 0]) (if (and (< k (string-length all)) (char=? (string-ref all k) #\0)) (loop (add1 k)) k)))
     (define body
       (cond
         [(= lead (string-length all)) "0.0"]                                   ; zero
         [else
          (define digits (string-trim (substring all lead) "0" #:left? #f #:repeat? #t))
          (define p (+ e (- (string-length int-part) lead 1)))                   ; d1.d2... x 10^p
          (cond
            [(or (< p -4) (>= p 16))
             (string-append (substring digits 0 1)
                            (if (> (string-length digits) 1) (string-append "." (substring digits 1)) "")
                            "e" (if (< p 0) "-" "+")
                            (let ([a (number->string (abs p))]) (if (< (string-length a) 2) (string-append "0" a) a)))]
            [(< p 0) (string-append "0." (make-string (- (- p) 1) #\0) digits)]
            [else
             (define padded (if (< (string-length digits) (add1 p))
                                (string-append digits (make-string (- (add1 p) (string-length digits)) #\0))
                                digits))
             (define frac (substring padded (add1 p)))
             (string-append (substring padded 0 (add1 p)) "." (if (string=? frac "") "0" frac))])]))
     (if neg? (string-append "-" body) body)]))
