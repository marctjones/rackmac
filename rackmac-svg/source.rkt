#lang racket/base
;; Where each element and attribute stands in an SVG file's own bytes, so that one can be changed and every other byte stays as it was. Pure.
;; Only for encodings in which < and " are the bytes that they are in ASCII; what is put in is written in ASCII, with other letters by their numbers.
(require racket/contract/base racket/list racket/match racket/string)
(provide
 (contract-out
  ;; name: with its prefix. from, to: all of it; open: the end of its first tag; close: where its last tag begins, the same as `to` for <a/>. kids: the elements in it.
  ;; attrs: (list name from to value) of each, from its name to after its closing quote, the value as it is written. texts: (cons from to) of the words right in it.
  [struct spot ([name string?] [from exact-nonnegative-integer?] [open exact-nonnegative-integer?] [close exact-nonnegative-integer?] [to exact-nonnegative-integer?]
                [attrs (listof (list/c string? exact-nonnegative-integer? exact-nonnegative-integer? string?))] [texts (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))] [kids (listof any/c)])]
  [find-spots (-> bytes? (or/c #f spot?))]                                  ; the root's, or #f for a file that is not in such an encoding, or that cannot be followed
  [spot-at (-> spot? (listof exact-nonnegative-integer?) (or/c #f spot?))]  ; by the places among the elements in it, from the root on
  [spot-value (-> spot? string? (or/c #f string?))]
  ;; Changes to the bytes: (list from to new). They do not overlap.
  [with-changes (-> bytes? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? bytes?)) bytes?)]
  [value-change (-> spot? string? (or/c #f string?) (listof list?))]        ; gives it this attribute, or with #f takes it away
  [raw-change (-> spot? string? string? list?)]                             ; another value for an attribute that is there, written as it is to be, in its own quotes
  [written (-> string? bytes?)]                                             ; for a value or for words
  [plain-words (-> string? string?)]))                                      ; of what is written in a file

(struct spot (name from open close to attrs texts kids) #:transparent)

(define name-rx #px#"^[A-Za-z_:\200-\377][-A-Za-z0-9_:.\200-\377]*")
(define attr-rx #px#"^\\s+([A-Za-z_:\200-\377][-A-Za-z0-9_:.\200-\377]*)\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)')")
(define most-deep 1000)

(define (find-spots bs)
  (define said (regexp-match #px#"^\\s*<[?]xml[^>]*encoding\\s*=\\s*[\"']([-A-Za-z0-9_.]+)" bs))
  (define plain? (and (not (regexp-match? #rx#"^\376\377|^\377\376" bs))
                      (or (not said) (regexp-match? #rx"^(utf-?8|us-ascii|ascii|iso-8859-[0-9]+|latin-?1|windows-125[0-9]|koi8-[ru])$" (string-downcase (bytes->string/latin-1 (second said)))))))
  (and plain?
       (let ([start (skip-doctype bs)])
         (and start (let/ec stop (let ([its (element bs start (lambda () (stop #f)) 0)]) its))))))

;; Past comments, instructions and a document type, to the root's <.
(define (skip-doctype bs)
  (let loop ([at 0])
    (define open (find bs #"<" at))
    (cond
      [(not open) #f]
      [(starts? bs #"<!--" open) (let ([end (find bs #"-->" open)]) (and end (loop (+ end 3))))]
      [(starts? bs #"<?" open) (let ([end (find bs #"?>" open)]) (and end (loop (+ end 2))))]
      [(starts? bs #"<!" open)
       ;; its names may have > in them, between quotes or in [ ]
       (let in ([i open] [deep 0] [ends #f])
         (cond [(>= i (bytes-length bs)) #f]
               [else
                (define c (integer->char (bytes-ref bs i)))
                (cond [ends (in (add1 i) deep (if (char=? c ends) #f ends))]
                      [(starts? bs #"<!--" i) (let ([end (find bs #"-->" i)]) (and end (in (+ end 3) deep #f)))]
                      [(memv c '(#\" #\')) (in (add1 i) deep c)]
                      [(char=? c #\[) (in (add1 i) (add1 deep) #f)]
                      [(char=? c #\]) (in (add1 i) (sub1 deep) #f)]
                      [(and (char=? c #\>) (<= deep 0)) (loop (add1 i))]
                      [else (in (add1 i) deep #f)])]))]
      [else open])))
(define (find bs what from) (let ([m (regexp-match-positions (byte-regexp (regexp-quote what)) bs (min from (bytes-length bs)))]) (and m (caar m))))
(define (starts? bs what at) (let ([end (+ at (bytes-length what))]) (and (<= end (bytes-length bs)) (equal? (subbytes bs at end) what))))

(define (element bs from fail deep)
  (when (> deep most-deep) (fail))
  (define name-end (let ([m (regexp-match-positions name-rx bs (add1 from))]) (if m (cdar m) (fail))))
  (define name (bytes->string/latin-1 (subbytes bs (add1 from) name-end)))
  (define-values (attrs after)
    (let loop ([at name-end] [out '()])
      (match (regexp-match-positions attr-rx bs at)
        [(list all its-name one other)
         (define value (or one other))
         (loop (cdr all) (cons (list (bytes->string/latin-1 (subbytes bs (car its-name) (cdr its-name))) (car its-name) (cdr all) (bytes->string/latin-1 (subbytes bs (car value) (cdr value)))) out))]
        [_ (values (reverse out) at)])))
  (define end (match (regexp-match-positions #px#"^\\s*(/?)>" bs after) [(list all slash) (list (cdr all) (< (car slash) (cdr slash)))] [_ (fail)]))
  (define open (first end))
  (cond
    [(second end) (spot name from open open open attrs '() '())]
    [else
     (let loop ([at open] [texts '()] [kids '()])
       (define next (or (find bs #"<" at) (fail)))
       (define its-texts (if (> next at) (cons (cons at next) texts) texts))
       (define (past what) (loop (+ (or (find bs what next) (fail)) (bytes-length what)) its-texts kids))
       (cond
         [(starts? bs #"</" next) (define close (or (find bs #">" next) (fail))) (spot name from open next (add1 close) attrs (reverse its-texts) (reverse kids))]
         [(starts? bs #"<!--" next) (past #"-->")]
         [(starts? bs #"<![CDATA[" next) (let ([end (+ 3 (or (find bs #"]]>" next) (fail)))]) (loop end (cons (cons next end) its-texts) kids))]
         [(starts? bs #"<?" next) (past #"?>")]
         [else (define k (element bs next fail (add1 deep))) (loop (spot-to k) its-texts (cons k kids))]))]))

(define (spot-at root place)
  (for/fold ([at root]) ([i (in-list place)]) (and at (< i (length (spot-kids at))) (list-ref (spot-kids at) i))))
(define (spot-value s name) (let ([a (assoc name (spot-attrs s))]) (and a (plain-words (fourth a)))))

(define (with-changes bs changes)
  (define-values (pieces at)
    (for/fold ([out '()] [at 0]) ([c (in-list (sort changes < #:key first))])
      (values (list* (third c) (subbytes bs at (max at (first c))) out) (max at (second c)))))
  (apply bytes-append (reverse (cons (subbytes bs at) pieces))))

(define (value-change s name value)
  (define its (assoc name (spot-attrs s)))
  (cond
    [(and its value) (list (list (second its) (third its) (bytes-append (string->bytes/latin-1 name) #"=\"" (written value) #"\"")))]
    [its (list (list (sub1 (second its)) (third its) #""))]       ; with the space before it
    [value (define at (+ (spot-from s) 1 (string-length (spot-name s)))) (list (list at at (bytes-append #" " (string->bytes/latin-1 name) #"=\"" (written value) #"\"")))]
    [else '()]))

(define (raw-change s name value)
  (match-define (list _ _ to old) (assoc name (spot-attrs s)))
  (list (- to 1 (string-length old)) (sub1 to) (string->bytes/latin-1 value)))

(define (written s)
  (define out (open-output-bytes))
  (for ([c (in-string s)])
    (define n (char->integer c))
    (case c
      [(#\&) (write-bytes #"&amp;" out)] [(#\<) (write-bytes #"&lt;" out)] [(#\>) (write-bytes #"&gt;" out)] [(#\") (write-bytes #"&quot;" out)]
      [else (cond [(or (<= 32 n 126) (memv c '(#\newline #\tab))) (write-byte n out)] [(< n 32) (void)] [else (write-string (format "&#~a;" n) out)])]))
  (get-output-bytes out))
(define (plain-words s)
  (regexp-replace* #px"&(?:#([0-9]{1,7})|#x([0-9a-fA-F]{1,6})|(amp|lt|gt|quot|apos));" s
                   (lambda (all dec hex name)
                     (define n (cond [dec (string->number dec)] [hex (string->number hex 16)] [else #f]))
                     (cond [name (case name [("amp") "&"] [("lt") "<"] [("gt") ">"] [("quot") "\""] [else "'"])]
                           [(and n (or (<= 1 n #xD7FF) (<= #xE000 n #x10FFFF))) (string (integer->char n))]
                           [else all]))))
