#lang racket/base
;; The filter that an Excel file has for a sheet or an Excel table: which values of a column show. It is kept in the file, and the rows that do not pass are
;; hidden there, so every program shows the same ones. (The filter by conditions is Rackmac's own, and only of the view: actions.rkt.)
(require racket/contract/base racket/list racket/string "formula.rkt" "number-format.rkt" "scan.rkt" "sheet.rkt" (only-in "sheet-xml.rkt" escaped unescaped))
(define index/c exact-nonnegative-integer?)
;; What a filter knows a cell by: its text, "" for an empty one; or its date, of which a filter may name only the year, or the year and the month.
(define key/c (or/c string? (list/c exact-integer?) (list/c exact-integer? exact-integer?) (list/c exact-integer? exact-integer? exact-integer?)))
(provide
 key/c
 (contract-out
  ;; table: its name, or #f for the sheet's own. The first row is the headings'. columns: a column of the file -> the keys that show, or 'other for what is not
  ;; read here, such as the ten largest.
  [struct file-filter ([table (or/c #f string?)] [top index/c] [left index/c] [bottom index/c] [right index/c] [columns (hash/c index/c (or/c 'other (listof key/c)) #:immutable #t #:flat? #t)])]
  [read-filter (-> bytes? (or/c #f string?) (or/c #f file-filter?))]                   ; the first in these bytes
  [filter-with (-> bytes? file-filter? bytes?)]                                        ; the element with this range and these columns, and what else it has
  [new-filter (-> bytes? bytes?)]                                                      ; one without anything in it, given the prefix of its name
  [filter-rx byte-pregexp?]
  [cell-key (-> sheet? index/c index/c key/c)]
  [passes? (-> (listof key/c) (-> key/c any/c))]
  [filter-hides (-> sheet? file-filter? (listof index/c))]                             ; the rows that do not pass; the sheet with all its rows
  [filter-active? (-> file-filter? boolean?)]
  ;; Each key of a column between two rows, without the rows that #:but says, how many cells have it, in order: numbers and dates by size, then texts, and the empty ones last.
  [column-keys (->* (sheet? index/c index/c index/c) (#:but (-> index/c any/c)) (listof (cons/c key/c index/c)))]
  [key->string (-> key/c string?)]))

(struct file-filter (table top left bottom right columns) #:transparent)
(define utf-8 string->bytes/utf-8)
(define (text b) (unescaped (bytes->string/utf-8 b #\?)))
(define filter-rx #px#"(?s:<((?:[^:<> /]+:)?autoFilter)(?=[\\s/>])[^>]*(?:(?<=/)>|>.*?</\\1>))")
(define column-rx #px#"(?s:<((?:[^:<> /]+:)?filterColumn)(?=[\\s/>])[^>]*(?:(?<=/)>|>.*?</\\1>))")
(define (attribute-of e name)
  (define m (regexp-match (byte-pregexp (bytes-append #"^[^>]*?\\s" name #"=(?:\"([^\"]*)\"|'([^']*)')")) e))
  (and m (text (or (cadr m) (caddr m)))))
(define (number-of e name) (let ([s (attribute-of e name)]) (and s (let ([n (string->number s)]) (and (exact-integer? n) n)))))

(define (place s)
  (define m (regexp-match #px"^[$]?([A-Za-z]{1,3})[$]?([1-9][0-9]*)$" s))
  (and m (cons (sub1 (string->number (caddr m))) (letters->column (string-upcase (cadr m))))))
(define (read-filter bs table)
  (define its (let ([m (regexp-match filter-rx bs)]) (and m (car m))))
  (define range (and its (string-split (or (attribute-of its #"ref") "") ":")))
  (define a (and range (pair? range) (place (first range))))
  (define z (and a (if (null? (cdr range)) a (place (second range)))))
  (and a z
       (file-filter table (car a) (cdr a) (car z) (cdr z)
                    (for/hasheqv ([c (in-list (regexp-match* column-rx its))] #:when (and (number-of c #"colId") (>= (number-of c #"colId") 0) (keys-in c)))
                      (values (+ (cdr a) (number-of c #"colId")) (keys-in c))))))
;; #f for a column that only says how its button looks.
(define (keys-in column)
  (define inside (cond [(regexp-match #px#"(?s:^<[^>]*(?<!/)>(.*)</[^>]*>$)" column) => cadr] [else #""]))
  (define filters (regexp-match #px#"(?s:<((?:[^:<> /]+:)?filters)(?=[\\s/>])[^>]*(?:(?<=/)>|>.*?</\\1>))" inside))
  (cond
    [(not (regexp-match? #rx#"<" inside)) #f]
    [(not filters) 'other]
    [else
     (define elements (regexp-match* #px#"<(?:[^:<> /]+:)?(?:filter|dateGroupItem)\\s[^>]*>" (car filters)))
     (define keys
       (for/list ([e (in-list elements)])
         (cond [(regexp-match? #rx#"dateGroupItem" e)
                (define date (map (lambda (name) (number-of e name)) '(#"year" #"month" #"day")))
                (define parts (case (attribute-of e #"dateTimeGrouping") [("year") 1] [("month") 2] [("day") 3] [else #f]))
                (and parts (andmap values (take date parts)) (take date parts))]
               [else (attribute-of e #"val")])))
     (cond [(memq #f keys) 'other]
           [(member (attribute-of (car filters) #"blank") '("1" "true")) (append keys '(""))]
           [else keys])]))

(define (new-filter prefix) (bytes-append #"<" prefix #"autoFilter/>"))
(define (filter-with old f)
  (define tag (car (regexp-match #rx#"^<[^>]*>" old)))
  (define name (cadr (regexp-match #px#"^<([^\\s/>]+)" tag)))
  (define prefix (cond [(regexp-match #rx#"^(.*:)" name) => cadr] [else #""]))
  (define (place r c) (string-append (column->letters c) (number->string (add1 r))))
  (define range (utf-8 (string-append (place (file-filter-top f) (file-filter-left f)) ":" (place (file-filter-bottom f) (file-filter-right f)))))
  (define kept (cond [(regexp-match #px#"(?s:^<[^>]*(?<!/)>(.*)</[^>]*>$)" old) => (lambda (m) (regexp-replace* column-rx (cadr m) #""))] [else #""]))
  (define columns
    (for/list ([c (in-list (sort (hash-keys (file-filter-columns f)) <))])
      (define keys (hash-ref (file-filter-columns f) c))
      (define-values (dates texts) (partition pair? keys))
      (bytes-append #"<" prefix #"filterColumn colId=\"" (utf-8 (number->string (- c (file-filter-left f)))) #"\"><" prefix #"filters" (if (member "" texts) #" blank=\"1\"" #"") #">"
                    (apply bytes-append (for/list ([t (in-list texts)] #:unless (string=? t "")) (bytes-append #"<" prefix #"filter val=\"" (utf-8 (escaped t)) #"\"/>")))
                    (apply bytes-append
                           (for/list ([d (in-list dates)])
                             (bytes-append #"<" prefix #"dateGroupItem"
                                           (apply bytes-append (for/list ([n (in-list d)] [name (in-list '(#" year" #" month" #" day"))]) (bytes-append name #"=\"" (utf-8 (number->string n)) #"\"")))
                                           #" dateTimeGrouping=\"" (list-ref '(#"year" #"month" #"day") (sub1 (length d))) #"\"/>")))
                    #"</" prefix #"filters></" prefix #"filterColumn>")))
  (define attributes (regexp-replace #px#"\\sref=(?:\"[^\"]*\"|'[^']*')" (regexp-replace #rx#"/?>$" (subbytes tag (add1 (bytes-length name))) #"") #""))
  (bytes-append #"<" name #" ref=\"" range #"\"" attributes #">" (apply bytes-append columns) kept #"</" name #">"))

;; ---- which rows pass --------------------------------------------------------------------------------

(define (cell-key s r c)
  (define found (cell-at s r c))
  (define v (and found (cell-value found)))
  (cond [(and (real? v) (<= 1 v 2958465) (date-format? (look-format (look-of s found)))) (let-values ([(y m d) (day->date (floor (inexact->exact v)) (sheet-date1904? s))]) (list y m d))]
        [else (string-trim (cell-text s r c))]))
(define (folded key) (if (string? key) (string-foldcase key) key))
(define (passes? keys)
  (define all (for/hash ([k (in-list keys)]) (values (folded k) #t)))
  (lambda (key)
    (define its (folded key))
    (or (hash-ref all its #f)
        (and (pair? its) (= (length its) 3) (or (hash-ref all (take its 2) #f) (hash-ref all (take its 1) #f))))))
(define (filter-active? f) (positive? (hash-count (file-filter-columns f))))
(define (filter-hides s f)
  (define tests (for/list ([(c keys) (in-hash (file-filter-columns f))] #:when (pair? keys)) (cons c (passes? keys))))
  (for/list ([r (in-inclusive-range (add1 (file-filter-top f)) (file-filter-bottom f))] #:unless (for/and ([t (in-list tests)]) ((cdr t) (cell-key s r (car t))))) r))

(define (column-keys s top bottom c #:but [left-out? (lambda (_) #f)])
  (define-values (counts sizes first-ones)      ; by the folded key; the first cell's way to write a text is the one that shows
    (for/fold ([counts (hash)] [sizes (hash)] [first-ones (hash)]) ([r (in-inclusive-range top bottom)] #:unless (left-out? r))
      (define key (cell-key s r c))
      (define k (folded key))
      (define found (cell-at s r c))
      (values (hash-update counts k add1 0) (if (and found (real? (cell-value found))) (hash-update sizes k values (cell-value found)) sizes) (hash-update first-ones k values key))))
  (define (before? a b)
    (define-values (x y) (values (hash-ref sizes a #f) (hash-ref sizes b #f)))
    (cond [(equal? a "") #f] [(equal? b "") #t] [(and x y) (< x y)] [x #t] [y #f] [else (string<? a b)]))
  (for/list ([k (in-list (sort (hash-keys counts) before?))]) (cons (hash-ref first-ones k) (hash-ref counts k))))
(define (key->string key)
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (cond [(string? key) (if (string=? key "") "(empty)" key)] [else (string-join (cons (number->string (car key)) (map two (cdr key))) "-")]))
