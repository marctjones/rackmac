#lang racket/base
;; Turning file bytes into editor text and back, without losing anything. Pure (no GUI).
;;
;; decode-file: bytes -> (values text encoding eol note)
;;   encoding: 'utf-8, 'utf-8-bom, 'utf-16le, 'utf-16be, 'windows-1252, 'latin-1 or 'binary
;;     (a file that is not valid UTF-8 is 'windows-1252 when it has any byte 0x80-0x9F, else 'latin-1)
;;   eol:      "\n", "\r\n" or "\r"  (the text itself always uses "\n")
;;   note:     #f, or a sentence to show the user (fallback encoding, mixed endings, binary)
;; decode-text: bytes -> (values text encoding note), the same choice of encoding with the line
;;   endings left as the file has them (a reader that keeps each line's own ending needs them).
;; encode-text: text encoding eol -> bytes, raising exn:fail:rackmac-encoding when a
;;   character cannot be represented (e.g. "€" in a Latin-1 file), instead of writing junk.
;; safe-write-bytes!: temp file in the same folder, same permissions, then rename over.
(require racket/string racket/file racket/list racket/path)
(provide decode-file decode-text encode-text safe-write-bytes! encoding-label eol-label
         (struct-out exn:fail:rackmac-encoding))

(struct exn:fail:rackmac-encoding exn:fail ())

(define (encoding-label e)
  (case e [(utf-8) "UTF-8"] [(utf-8-bom) "UTF-8 with BOM"] [(utf-16le) "UTF-16 LE"]
    [(utf-16be) "UTF-16 BE"] [(latin-1) "Latin-1"] [(windows-1252) "Windows-1252"] [(binary) "Binary"] [else (format "~a" e)]))

;; The status bar's line-ending segment and the Line Endings… command share this label.
(define (eol-label e) (cond [(equal? e "\n") "LF"] [(equal? e "\r\n") "CRLF"] [(equal? e "\r") "CR"] [else (format "~a" e)]))

;; ---- UTF-16 (done by hand so it works the same everywhere) -----------------

(define (utf-16->string bs big?)
  (define n (quotient (bytes-length bs) 2))
  (define (unit i) (if big?
                       (+ (* 256 (bytes-ref bs (* 2 i))) (bytes-ref bs (add1 (* 2 i))))
                       (+ (bytes-ref bs (* 2 i)) (* 256 (bytes-ref bs (add1 (* 2 i)))))))
  (define out (open-output-string))
  (let loop ([i 0])
    (when (< i n)
      (define u (unit i))
      (cond
        [(and (<= #xD800 u #xDBFF) (< (add1 i) n) (<= #xDC00 (unit (add1 i)) #xDFFF))
         (write-char (integer->char (+ #x10000 (* (- u #xD800) #x400) (- (unit (add1 i)) #xDC00))) out)
         (loop (+ i 2))]
        [(<= #xD800 u #xDFFF) (raise (exn:fail:rackmac-encoding "unpaired UTF-16 surrogate" (current-continuation-marks)))]
        [else (write-char (integer->char u) out) (loop (add1 i))])))
  (get-output-string out))

(define (string->utf-16 s big?)
  (define out (open-output-bytes))
  (define (put u) (if big?
                      (write-bytes (bytes (quotient u 256) (remainder u 256)) out)
                      (write-bytes (bytes (remainder u 256) (quotient u 256)) out)))
  (for ([c (in-string s)])
    (define cp (char->integer c))
    (cond [(< cp #x10000) (put cp)]
          [else (define v (- cp #x10000))
                (put (+ #xD800 (quotient v #x400))) (put (+ #xDC00 (remainder v #x400)))]))
  (get-output-bytes out))

;; ---- Windows-1252 -------------------------------------------------------------
;; Bytes 0x80-0x9F, as Unicode. The five bytes cp1252 leaves undefined (0x81 0x8D 0x8F 0x90 0x9D)
;; map to U+0081 etc. as the WHATWG standard does, so every byte sequence round-trips.
(define cp1252-high
  (vector #x20AC #x81 #x201A #x0192 #x201E #x2026 #x2020 #x2021 #x02C6 #x2030 #x0160 #x2039 #x0152 #x8D #x017D #x8F
          #x90 #x2018 #x2019 #x201C #x201D #x2022 #x2013 #x2014 #x02DC #x2122 #x0161 #x203A #x0153 #x9D #x017E #x0178))
(define cp1252-reverse
  (for/hasheqv ([u (in-vector cp1252-high)] [i (in-naturals #x80)]) (values u i)))

(define (bytes->string/cp1252 bs)
  (define s (bytes->string/latin-1 bs))
  (define out (string-copy s))
  (for ([b (in-bytes bs)] [i (in-naturals)] #:when (<= #x80 b #x9F))
    (string-set! out i (integer->char (vector-ref cp1252-high (- b #x80)))))
  out)

(define (string->bytes/cp1252 s)
  (define out (make-bytes (string-length s)))
  (for ([c (in-string s)] [i (in-naturals)])
    (define u (char->integer c))
    (define b (cond [(or (< u #x80) (<= #xA0 u #xFF)) u]
                    [else (hash-ref cp1252-reverse u #f)]))
    (unless b
      (raise (exn:fail:rackmac-encoding
              (format "\"~a\" cannot be saved in a Windows-1252 file. Remove it, or save a copy as UTF-8." c)
              (current-continuation-marks))))
    (bytes-set! out i b))
  out)

;; ---- line endings -------------------------------------------------------

;; Counted in one pass, without building a list of every position: a large file (a Docling
;; document can be megabytes of JSON) has hundreds of thousands of line endings.
(define (detect-eol s)
  (define n (string-length s))
  (define-values (lf crlf cr)
    (let loop ([i 0] [lf 0] [crlf 0] [cr 0])
      (cond
        [(= i n) (values lf crlf cr)]
        [(char=? (string-ref s i) #\return)
         (if (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\newline))
             (loop (+ i 2) lf (add1 crlf) cr)
             (loop (add1 i) lf crlf (add1 cr)))]
        [(char=? (string-ref s i) #\newline) (loop (add1 i) (add1 lf) crlf cr)]
        [else (loop (add1 i) lf crlf cr)])))
  (define kinds (filter (lambda (p) (> (cdr p) 0)) (list (cons "\n" lf) (cons "\r\n" crlf) (cons "\r" cr))))
  (cond [(null? kinds) (values "\n" #f)]
        [(null? (cdr kinds)) (values (car (car kinds)) #f)]
        [else (define winner (car (argmax cdr kinds)))
              (values winner (format "This file mixes line endings; they will be saved as ~a."
                                     (case winner [("\n") "LF"] [("\r\n") "CRLF"] [else "CR"])))]))

;; CRLF and lone CR become LF, in one pass that copies the text between them (about four times
;; faster than a regexp replace on an 11 MB CRLF file: 0.15 s against 0.56 s).
(define (normalize-eol s)
  (define n (string-length s))
  (define out (open-output-string))
  (let loop ([start 0] [i 0])
    (cond
      [(= i n) (write-string s out start n)]
      [(char=? (string-ref s i) #\return)
       (write-string s out start i)
       (write-char #\newline out)
       (define next (if (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\newline)) (+ i 2) (add1 i)))
       (loop next next)]
      [else (loop start (add1 i))]))
  (get-output-string out))

;; ---- decode / encode ------------------------------------------------------

(define (decode-file bs)
  (define-values (text enc note) (decode-text bs))
  (cond
    [(eq? enc 'binary) (values text enc "\n" note)]
    [else
     (define-values (eol mixed) (detect-eol text))
     ;; no CR anywhere means nothing to rewrite: skip a regexp pass over the whole text
     (values (if (and (equal? eol "\n") (not mixed)) text (normalize-eol text)) enc eol (or note mixed))]))

(define (decode-text bs)
  (cond
    [(and (>= (bytes-length bs) 3) (equal? (subbytes bs 0 3) #"\357\273\277"))
     (values (bytes->string/utf-8 (subbytes bs 3) #\uFFFD) 'utf-8-bom #f)]
    [(and (>= (bytes-length bs) 2) (equal? (subbytes bs 0 2) #"\377\376"))
     (values (utf-16->string (subbytes bs 2) #f) 'utf-16le #f)]
    [(and (>= (bytes-length bs) 2) (equal? (subbytes bs 0 2) #"\376\377"))
     (values (utf-16->string (subbytes bs 2) #t) 'utf-16be #f)]
    [(for/or ([b (in-bytes bs)]) (zero? b))
     (values (bytes->string/latin-1 bs) 'binary
             "This looks like a binary file, so it is open read-only.")]
    [(with-handlers ([exn:fail:contract? (lambda (e) #f)]) (bytes->string/utf-8 bs))
     => (lambda (s) (values s 'utf-8 #f))]
    [(for/or ([b (in-bytes bs)]) (<= #x80 b #x9F))
     (values (bytes->string/cp1252 bs) 'windows-1252
             "This file is not valid UTF-8, so it was opened as Windows-1252 and will be saved that way.")]
    [else
     (values (bytes->string/latin-1 bs) 'latin-1
             "This file is not valid UTF-8, so it was opened as Latin-1 and will be saved that way.")]))

(define (encode-text text enc eol)
  (define s (if (equal? eol "\n") text (string-replace text "\n" eol)))
  (case enc
    [(utf-8) (string->bytes/utf-8 s)]
    [(utf-8-bom) (bytes-append #"\357\273\277" (string->bytes/utf-8 s))]
    [(utf-16le) (bytes-append #"\377\376" (string->utf-16 s #f))]
    [(utf-16be) (bytes-append #"\376\377" (string->utf-16 s #t))]
    [(latin-1)
     (define bad (for/first ([c (in-string s)] #:when (> (char->integer c) 255)) c))
     (when bad
       (raise (exn:fail:rackmac-encoding
               (format "\"~a\" cannot be saved in a Latin-1 file. Remove it, or save a copy as UTF-8." bad)
               (current-continuation-marks))))
     (string->bytes/latin-1 s)]
    [(windows-1252) (string->bytes/cp1252 s)]
    [(binary) (raise (exn:fail:rackmac-encoding "Binary files are read-only in Rackmac." (current-continuation-marks)))]
    [else (error 'encode-text "unknown encoding ~a" enc)]))

;; ---- safe write ------------------------------------------------------------

;; #:permissions, when given, is set on the new file instead of copying the old one's (the
;; recovery store uses it to keep snapshots private, #74).
(define (safe-write-bytes! path bs #:permissions [perms #f])
  ;; Write through a symlink to its target, so the link itself survives.
  (define target (if (link-exists? path) (normalize-path path) path))
  (define-values (dir name _d) (split-path (path->complete-path target)))
  (define tmp (make-temporary-file (string-append "." (path->string name) ".~a.tmp") #f dir))
  (with-handlers ([(lambda (e) #t) (lambda (e) (when (file-exists? tmp) (delete-file tmp)) (raise e))])
    (when perms (file-or-directory-permissions tmp perms))   ; before any text is written
    (call-with-output-file tmp #:exists 'truncate (lambda (o) (write-bytes bs o)))
    (cond [perms (void)]
          [(file-exists? target)
           (file-or-directory-permissions tmp (file-or-directory-permissions target 'bits))])
    (rename-file-or-directory tmp target #t)))
