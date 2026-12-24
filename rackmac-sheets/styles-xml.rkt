#lang racket/base
;; Another number format for a cell's style, in the bytes of xl/styles.xml.
(require racket/contract/base racket/list racket/string "sheet-xml.rkt")
(provide (contract-out
          ;; Gives the part, and the number of the style that is like this one but for its number format: one that is there, or a new last one.
          [style-with-format (-> bytes? exact-nonnegative-integer? string? (values bytes? exact-nonnegative-integer?))]))

(define built-in
  (hash "0%" 9 "0.00%" 10 "#,##0" 3 "#,##0.00" 4 "m/d/yyyy" 14 "h:mm AM/PM" 18 "h:mm:ss AM/PM" 19 "h:mm" 20 "h:mm:ss" 21 "m/d/yyyy h:mm" 22))
(define (bytes-of n) (string->bytes/latin-1 (number->string n)))
(define (tag name) (byte-pregexp (bytes-append #"(?s:<((?:[^:<> /]+:)?)" name #"(?:\\s[^>]*)?(?:(?<=/)>|>(.*?)</(?:[^:<> /]+:)?" name #">))")))
(define-values (formats-tag format-tag styles-tag style-tag) (values (tag #"numFmts") (tag #"numFmt") (tag #"cellXfs") (tag #"xf")))

(define (style-with-format bs style code)
  (define-values (with id) (format-id bs code))
  (define section (regexp-match-positions styles-tag with))
  (define all (if section (map car (regexp-match-positions* style-tag with (caar section) (cdar section) #:match-select values)) '()))
  (cond
    [(>= style (length all)) (values bs style)]
    [else
     (define old (subbytes with (car (list-ref all style)) (cdr (list-ref all style))))
     (define end (cdar (regexp-match-positions #rx#"^<[^>]*>" old)))
     (define plain (regexp-replace* #px#"\\s(?:numFmtId|applyNumberFormat)=(?:\"[^\"]*\"|'[^']*')" (subbytes old 0 end) #""))
     (define now (bytes-append (regexp-replace #px#"^<[^ \t\r\n/>]+" plain (lambda (all) (bytes-append all #" numFmtId=\"" (bytes-of id) #"\" applyNumberFormat=\"1\""))) (subbytes old end)))
     (define there (index-where all (lambda (p) (equal? (subbytes with (car p) (cdr p)) now))))
     (cond
       [there (values with there)]
       [else
        (define last-end (cdr (last all)))
        (values (bytes-append (subbytes with 0 (caar section)) (counted (subbytes with (caar section) last-end) (add1 (length all))) now (subbytes with last-end)) (length all))])]))
;; With another count in its first tag.
(define (counted bs n)
  (define end (cdar (regexp-match-positions #rx#"^<[^>]*>" bs)))
  (bytes-append (regexp-replace #px#"(\\scount=)(?:\"[^\"]*\"|'[^']*')" (subbytes bs 0 end) (lambda (_all name) (bytes-append name #"\"" (bytes-of n) #"\""))) (subbytes bs end)))

(define (format-id bs code)
  (define section (regexp-match-positions formats-tag bs))
  (define all (if section (regexp-match* format-tag bs (caar section) (cdar section)) '()))
  (define (attribute of name) (let ([m (regexp-match (byte-pregexp (bytes-append #"\\s" name #"=(?:\"([^\"]*)\"|'([^']*)')")) of)]) (and m (or (cadr m) (caddr m)))))
  (define (id-of e) (or (string->number (bytes->string/latin-1 (or (attribute e #"numFmtId") #"0"))) 0))
  (define written (string->bytes/utf-8 (escaped code)))
  (cond
    [(hash-ref built-in code #f) => (lambda (id) (values bs id))]
    [(findf (lambda (e) (equal? (attribute e #"formatCode") written)) all) => (lambda (e) (values bs (id-of e)))]
    [else
     (define id (add1 (apply max 163 (map id-of all))))
     (define prefix (or (cadr (regexp-match #px#"<((?:[^:<> /?!]+:)?)styleSheet[\\s>]" bs)) #""))
     (define new (bytes-append #"<" prefix #"numFmt numFmtId=\"" (bytes-of id) #"\" formatCode=\"" written #"\"/>"))
     (define-values (open close) (values (bytes-append #"<" prefix #"numFmts count=\"") (bytes-append #"</" prefix #"numFmts>")))
     (values
      (cond
        [(pair? all)
         (define last-end (cdr (last (regexp-match-positions* format-tag bs (caar section) (cdar section)))))
         (bytes-append (subbytes bs 0 (caar section)) (counted (subbytes bs (caar section) last-end) (add1 (length all))) new (subbytes bs last-end))]
        [else
         (define at (if section (caar section) (cdar (regexp-match-positions #px#"<(?:[^:<> /?!]+:)?styleSheet(?:\\s[^>]*)?>" bs))))
         (bytes-append (subbytes bs 0 at) open #"1\">" new close (subbytes bs (if section (cdar section) at)))])
      id)]))
