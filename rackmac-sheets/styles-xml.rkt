#lang racket/base
;; Another look for a cell's style, in the bytes of xl/styles.xml. A style names its font, fill and number format by their places in lists, and other cells may
;; have the same ones, so a changed one is a new last one unless it is there already.
(require racket/contract/base racket/list racket/match racket/string "changes.rkt" (only-in "number-format.rkt" built-in-format) "sheet-xml.rkt")
(define index/c exact-nonnegative-integer?)
(provide (contract-out
          [style-code (-> bytes? index/c string?)]      ; the code of a style's number format
          [open-styles (-> bytes? (listof index/c))]    ; of cells that can be typed in while their sheet is protected
          ;; Gives the part, and the number of the style that is like this one but for its bold, its fill, its number format or how its words stand; #f when the file has no
          ;; list to put it in.
          [style-with (-> bytes? index/c looks/c (values bytes? (or/c #f index/c)))]))

(define built-in
  (hash "General" 0 "0%" 9 "0.00%" 10 "#,##0" 3 "#,##0.00" 4 "m/d/yyyy" 14 "h:mm AM/PM" 18 "h:mm:ss AM/PM" 19 "h:mm" 20 "h:mm:ss" 21 "m/d/yyyy h:mm" 22 "@" 49))
(define (bytes-of n) (string->bytes/latin-1 (number->string n)))

;; ---- lists ------------------------------------------------------------------------------------------

(define in-tag #"(?:\\s(?:[^>\"']|\"[^\"]*\"|'[^']*')*?)?")
(define (whole name) (byte-pregexp (bytes-append #"(?s:<(?:[^:<> /]+:)?" name in-tag #"(?:/>|>.*?</(?:[^:<> /]+:)?" name #">))")))
(define-values (formats-list format-item) (values (whole #"numFmts") (whole #"numFmt")))
(define-values (fonts-list font-item) (values (whole #"fonts") (whole #"font")))
(define-values (fills-list fill-item) (values (whole #"fills") (whole #"fill")))
(define-values (styles-list style-item) (values (whole #"cellXfs") (whole #"xf")))

(define (section bs in) (let ([m (regexp-match-positions in bs)]) (and m (car m))))
(define (items bs in item) (let ([at (section bs in)]) (if at (regexp-match* item bs (car at) (cdr at)) '())))
;; The part with an item in a list that has some, and the item's place.
(define (with-item bs in item new)
  (define at (section bs in))
  (define all (regexp-match-positions* item bs (car at) (cdr at)))
  (define there (index-where all (lambda (p) (equal? (subbytes bs (car p) (cdr p)) new))))
  (cond [there (values bs there)]
        [else (define end (cdr (last all)))
              (values (bytes-append (subbytes bs 0 (car at)) (with-attributes (subbytes bs (car at) end) (list (cons #"count" (bytes-of (add1 (length all)))))) new (subbytes bs end)) (length all))]))
(define (tag-end bs) (cdar (regexp-match-positions (byte-pregexp (bytes-append #"^<[^\\s/>]+" in-tag #"/?>")) bs)))
(define (attribute-named name) (byte-pregexp (bytes-append #"\\s" name #"=(?:\"([^\"]*)\"|'([^']*)')")))
(define (attribute bs name) (let ([m (regexp-match (attribute-named name) bs 0 (tag-end bs))]) (and m (or (cadr m) (caddr m)))))
(define (attribute-number bs name) (or (string->number (bytes->string/latin-1 (or (attribute bs name) #"0"))) 0))
(define (with-attributes bs all)      ; in its first tag
  (define end (tag-end bs))
  (define plain (for/fold ([tag (subbytes bs 0 end)]) ([a (in-list all)]) (regexp-replace* (attribute-named (car a)) tag #"")))
  (define its (apply bytes-append (for/list ([a (in-list all)]) (bytes-append #" " (car a) #"=\"" (cdr a) #"\""))))
  (bytes-append (regexp-replace #px#"^<[^\\s/>]+" plain (lambda (all) (bytes-append all its))) (subbytes bs end)))

;; ---- a style ----------------------------------------------------------------------------------------

(define (style-with bs style its)
  (define all (items bs styles-list style-item))
  (cond
    [(>= style (length all)) (values bs #f)]
    [else
     (define old (list-ref all style))
     (define-values (with changes) (part-of-style bs old its))
     (define now
       (case (car its)
         [(align) (aligned old #"horizontal" (string->bytes/latin-1 (symbol->string (cadr its))))]
         [(wrap) (aligned old #"wrapText" (if (cadr its) #"1" #"0"))]
         [else old]))
     (if changes (with-item with styles-list style-item (with-attributes now changes)) (values bs #f))]))

;; The part with what the style is to name, and the style's attributes for it; #f when the file has no list to put it in.
(define (part-of-style bs old its)
  (match its
    [(list 'format code)
     (define-values (with id) (format-id bs code))
     (values with (list (cons #"numFmtId" (bytes-of id)) (cons #"applyNumberFormat" #"1")))]
    [(list 'bold on?)
     (define fonts (items bs fonts-list font-item))
     (define n (attribute-number old #"fontId"))
     (cond [(>= n (length fonts)) (values bs #f)]
           [else (define-values (with now) (with-item bs fonts-list font-item (font-bold (list-ref fonts n) on?)))
                 (values with (list (cons #"fontId" (bytes-of now)) (cons #"applyFont" #"1")))])]
    [(list (or 'align 'wrap) _) (values bs (list (cons #"applyAlignment" #"1")))]
    [(list 'fill color)
     (cond [(null? (items bs fills-list fill-item)) (values bs #f)]
           [else (define-values (with now) (if color (with-item bs fills-list fill-item (fill-of (prefix-of bs) color)) (values bs 0)))      ; the first is none, by the standard
                 (values with (list (cons #"fillId" (bytes-of now)) (cons #"applyFill" (if color #"1" #"0"))))])]))

(define alignment (whole #"alignment"))
(define (aligned style name-of value)
  (define at (list (cons name-of value)))
  (define end (tag-end style))
  (define open (subbytes style 0 end))
  (define there (section style alignment))
  (define name (cadr (regexp-match #px#"^<([^\\s/>]+)" open)))
  (cond
    [there (bytes-append (subbytes style 0 (car there)) (with-attributes (subbytes style (car there) (cdr there)) at) (subbytes style (cdr there)))]
    [else      ; it comes first
     (define new (with-attributes (bytes-append #"<" (regexp-replace #rx#"[^:]*$" name #"") #"alignment/>") at))
     (if (regexp-match? #rx#"/>$" open)
         (bytes-append (subbytes open 0 (- end 2)) #">" new #"</" name #">")
         (bytes-append open new (subbytes style end)))]))
(define (font-bold font on?)
  (define end (tag-end font))
  (define plain (regexp-replace* #px#"<(?:[^:<> /]+:)?b(?:\\s[^>]*)?(?:/>|>\\s*</[^>]*>)" font #""))
  (define open (subbytes font 0 end))
  (define name (cadr (regexp-match #px#"^<([^\\s/>]+)" open)))
  (define prefix (cadr (regexp-match #rx#"^(.*:)?" name)))
  (define b (bytes-append #"<" (or prefix #"") #"b/>"))
  (cond [(not on?) plain]
        [(regexp-match? #rx#"/>$" open) (bytes-append (subbytes font 0 (- end 2)) #">" b #"</" name #">")]
        [else (bytes-append open b (subbytes plain end))]))
(define (fill-of p color)
  (bytes-append #"<" p #"fill><" p #"patternFill patternType=\"solid\"><" p #"fgColor rgb=\"FF" (string->bytes/latin-1 (string-upcase (substring color 1))) #"\"/><" p #"bgColor indexed=\"64\"/></" p #"patternFill></" p #"fill>"))
(define (prefix-of bs) (or (cadr (regexp-match #px#"<((?:[^:<> /?!]+:)?)styleSheet[\\s>]" bs)) #""))

;; A cell is locked unless its style says otherwise.
(define protection (whole #"protection"))
(define (open-styles bs)
  (for/list ([style (in-list (items bs styles-list style-item))] [i (in-naturals)]
             #:when (let ([at (section style protection)]) (and at (member (attribute (subbytes style (car at) (cdr at)) #"locked") '(#"0" #"false")))))
    i))

;; ---- number formats ---------------------------------------------------------------------------------

(define (style-code bs style)
  (define all (items bs styles-list style-item))
  (define id (if (< style (length all)) (attribute-number (list-ref all style) #"numFmtId") 0))
  (define own (findf (lambda (e) (= (attribute-number e #"numFmtId") id)) (items bs formats-list format-item)))
  (if own (unescaped (bytes->string/utf-8 (or (attribute own #"formatCode") #"General") #\?)) (built-in-format id)))
(define (format-id bs code)
  (define all (items bs formats-list format-item))
  (define written (string->bytes/utf-8 (escaped code)))
  (cond
    [(hash-ref built-in code #f) => (lambda (id) (values bs id))]
    [(findf (lambda (e) (equal? (attribute e #"formatCode") written)) all) => (lambda (e) (values bs (attribute-number e #"numFmtId")))]
    [else
     (define id (add1 (apply max 163 (map (lambda (e) (attribute-number e #"numFmtId")) all))))
     (define prefix (prefix-of bs))
     (define new (bytes-append #"<" prefix #"numFmt numFmtId=\"" (bytes-of id) #"\" formatCode=\"" written #"\"/>"))
     (cond
       [(pair? all) (let-values ([(with _place) (with-item bs formats-list format-item new)]) (values with id))]
       [else      ; the list comes first
        (define at (or (section bs formats-list) (let ([end (cdar (regexp-match-positions #px#"<(?:[^:<> /?!]+:)?styleSheet(?:\\s[^>]*)?>" bs))]) (cons end end))))
        (values (bytes-append (subbytes bs 0 (car at)) #"<" prefix #"numFmts count=\"1\">" new #"</" prefix #"numFmts>" (subbytes bs (cdr at))) id)])]))
