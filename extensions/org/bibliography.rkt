#lang rackmac/part
;; Reads a bibliography: a .bib file of BibTeX or BibLaTeX, or a .json file of CSL, as Zotero writes both. It gives the works in it with the words that LaTeX marks up as plain text.
;; What cannot be read is passed over. It knows nothing of Org or Rackmac.
(require racket/list racket/string)
(provide (struct-out work) (struct-out person) read-bibliography plain-tex)

;; fields: name -> words, under BibLaTeX's names, such as "title", "journaltitle", "booktitle", "publisher", "volume", "pages" and "year". authors: when nobody is named, the editors.
(struct work (key type authors editors? fields) #:transparent)
;; family: with "van der" before it. given: or "". An organization has only a family.
(struct person (family given) #:transparent)

(define (read-bibliography name text) (if (regexp-match? #px"(?i:[.]json)$" name) (read-csl text) (read-bib text)))

;; ------------------------------------------------------------------------------------------------ BibTeX

(define (read-bib s)
  (define all
    (let loop ([at 0] [short months] [found '()])
      (define m (regexp-match-positions #px"@[ \t\r\n]*([A-Za-z]+)[ \t\r\n]*([{(])" s at))
      (cond
        [(not m) (reverse found)]
        [else
         (define type (string-downcase (substring s (car (second m)) (cdr (second m)))))
         (define from (cdr (first m)))
         (cond
           [(string=? type "comment") (loop from short found)]
           [(member type '("string" "preamble"))
            (define-values (fields end) (read-fields s from short))
            (loop end (for/fold ([short short]) ([f (in-list fields)]) (hash-set short (car f) (cdr f))) found)]
           [else
            (define k (regexp-match-positions #px"^[ \t\r\n]*([^,{}()\"= \t\r\n]+)[ \t\r\n]*(?:,|(?=[})]))" s from))
            (cond [k (define-values (fields end) (read-fields s (cdr (first k)) short))
                     (loop end short (cons (list (substring s (car (second k)) (cdr (second k))) type (make-immutable-hash (reverse fields))) found))]
                  [else (loop from short found)])])])))
  (define by-key (for/hash ([e (in-list all)]) (values (first e) (third e))))
  (for/list ([e (in-list all)])
    (define own (third e))
    ;; What a chapter leaves to the book that `crossref` names. The book's title is its booktitle.
    (define parent (hash-ref by-key (hash-ref own "crossref" "") #f))
    (define with-parent
      (if parent (for/fold ([its own]) ([(k v) (in-hash (if (hash-ref parent "title" #f) (hash-set (hash-remove parent "title") "booktitle" (hash-ref parent "title")) parent))])
                   (if (hash-ref its k #f) its (hash-set its k v)))
          own))
    (work-of (first e) (second e) with-parent)))
(define months (for/hash ([m (in-list '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec"))]) (values m m)))

;; `name = value, ...` up to the brace that ends the entry -> list of (name . words), the latest first, and where it ends
(define (read-fields s from short)
  (let loop ([at from] [fields '()])
    (define m (regexp-match-positions #px"^[ \t\r\n,]*([^={}()\", \t\r\n]+)[ \t\r\n]*=[ \t\r\n]*" s at))
    (cond
      [m (define-values (words end) (read-value s (cdr (first m)) short))
         (if words (loop end (cons (cons (string-downcase (substring s (car (second m)) (cdr (second m)))) words) fields)) (values fields end))]
      [else (values fields at)])))
;; "..." or {...} or a number or a name, joined by # -> words or #f, and where it ends
(define (read-value s from short)
  (let loop ([at from] [words ""])
    (define c (and (< at (string-length s)) (string-ref s at)))
    (define end (case c [(#\{) (braces-end s (add1 at) #\})] [(#\") (braces-end s (add1 at) #\")] [else #f]))
    (define bare (and (not (memv c '(#\{ #\"))) (regexp-match #px"^[^={}()\",# \t\r\n]+" s at)))
    (define-values (its stop)
      (cond [end (values (substring s (add1 at) end) (add1 end))]
            [bare (values (hash-ref short (string-downcase (first bare)) (first bare)) (+ at (string-length (first bare))))]
            [else (values #f (min (string-length s) (add1 at)))]))
    (define more (and its (regexp-match-positions #px"^[ \t\r\n]*#[ \t\r\n]*" s stop)))
    (cond [(not its) (values #f stop)]
          [more (loop (cdr (first more)) (string-append words its))]
          [else (values (string-append words its) stop)])))
(define (braces-end s from closing)
  (let loop ([i from] [deep 0])
    (cond [(>= i (string-length s)) #f]
          [else (define c (string-ref s i))
                (cond [(char=? c #\\) (loop (+ i 2) deep)]
                      [(and (= deep 0) (char=? c closing)) i]
                      [(char=? c #\{) (loop (add1 i) (add1 deep))]
                      [(char=? c #\}) (if (= deep 0) #f (loop (add1 i) (sub1 deep)))]
                      [else (loop (add1 i) deep)])])))

(define (work-of key type fields)
  (define (field . names) (for/or ([n (in-list names)]) (let ([w (hash-ref fields n #f)]) (and w (not (string=? (string-trim w) "")) w))))
  (define authors (people (or (field "author") "")))
  (define editors (people (or (field "editor") "")))
  (define (said name . from) (let ([w (apply field from)]) (if w (list (cons name (string-join (string-split (plain-tex w))))) '())))
  (define year (let ([m (regexp-match #px"[0-9]{4}" (or (field "date" "year") ""))]) (cond [m (list (cons "year" (first m)))] [else (said "year" "year" "date")])))
  (work key type (if (null? authors) editors authors) (and (null? authors) (pair? editors))
        (make-immutable-hash
         (append (said "title" "title") (said "subtitle" "subtitle") (said "journaltitle" "journaltitle" "journal") (said "booktitle" "booktitle" "maintitle") (said "publisher" "publisher" "institution" "school" "organization")
                 (said "volume" "volume") (said "number" "number" "issue") (said "pages" "pages") (said "edition" "edition") (said "howpublished" "howpublished") (said "note" "note") year
                 (let ([w (field "doi")]) (if w (list (cons "doi" (bare-doi w))) '())) (let ([w (field "url")]) (if w (list (cons "url" (regexp-replace* #px"\\\\([%#&_~{}])" (string-trim w) "\\1"))) '()))))))
(define (bare-doi w) (regexp-replace* #px"\\\\([%#&_])" (regexp-replace #px"^(?i:https?://(?:dx[.])?doi[.]org/|doi:)" (string-trim w) "") "\\1"))

;; "Knuth, Donald E. and van der Berg, Jan and {World Health Organization} and others"
(define (people words)
  (define all (filter (lambda (w) (not (string=? w ""))) (map string-trim (split-outside words #px"^[ \t\r\n]+and(?=[ \t\r\n])"))))
  (for/list ([w (in-list all)])
    (define parts (map string-trim (split-outside w #px"^,")))
    (define its (split-outside (first parts) #px"^[ \t\r\n~]+"))
    (cond
      [(string=? w "others") (person "others" #f)]
      [(regexp-match? #px"^[{][^{}]*[}]$" w) (person (plain-words w) "")]
      [(pair? (rest parts)) (person (plain-words (first parts)) (plain-words (string-join (if (pair? (rest (rest parts))) (list (third parts) (second parts)) (list (second parts))) ", ")))]
      [(null? (rest its)) (person (plain-words w) "")]
      [else
       ;; Without a comma the family is the last word, and what stands before it from the first word in small letters
       (define small (or (index-where its (lambda (p) (regexp-match? #px"^\\p{Ll}" p))) (sub1 (length its))))
       (define-values (given family) (split-at its (min small (sub1 (length its)))))
       (person (plain-words (string-join family " ")) (plain-words (string-join given " ")))])))
(define (plain-words w) (string-join (string-split (plain-tex w))))
;; Cut at what fits outside of braces.
(define (split-outside s rx)
  (let loop ([i 0] [from 0] [deep 0])
    (cond [(>= i (string-length s)) (list (substring s from))]
          [else (define c (string-ref s i))
                (define m (and (= deep 0) (regexp-match-positions rx s i)))
                (cond [(and m (> (cdr (first m)) i)) (cons (substring s from i) (loop (cdr (first m)) (cdr (first m)) 0))]
                      [(char=? c #\\) (loop (+ i 2) from deep)]
                      [(char=? c #\{) (loop (add1 i) from (add1 deep))] [(char=? c #\}) (loop (add1 i) from (max 0 (sub1 deep)))]
                      [else (loop (add1 i) from deep)])])))

;; ---- what LaTeX writes for letters and signs, as plain text

(define accents (hash "`" "\u0300" "'" "\u0301" "^" "\u0302" "~" "\u0303" "=" "\u0304" "u" "\u0306" "." "\u0307" "\"" "\u0308" "r" "\u030A" "H" "\u030B" "v" "\u030C" "d" "\u0323" "c" "\u0327" "k" "\u0328" "b" "\u0331"))
(define letters (hash "ss" "\u00DF" "ae" "\u00E6" "AE" "\u00C6" "oe" "\u0153" "OE" "\u0152" "o" "\u00F8" "O" "\u00D8" "l" "\u0142" "L" "\u0141" "aa" "\u00E5" "AA" "\u00C5" "i" "\u0131" "j" "\u0237" "dh" "\u00F0" "DH" "\u00D0" "th" "\u00FE" "TH" "\u00DE"
                      "textendash" "\u2013" "textemdash" "\u2014" "ldots" "\u2026" "dots" "\u2026" "textquoteright" "\u2019" "textquoteleft" "\u2018" "textbackslash" "\\" "textasciitilde" "~" "S" "\u00A7" "P" "\u00B6" "pounds" "\u00A3" "copyright" "\u00A9"))
(define (plain-tex s)
  (define (accented mark letter) (string-normalize-nfc (string-append (case letter [("\\i" "\u0131") "i"] [("\\j" "\u0237") "j"] [else letter]) (hash-ref accents mark))))
  (define marked
    (regexp-replace* #px"\\\\([`'^~=.\"])[ \t]*(?:\\{[ \t]*(\\\\[ij]|\\p{L})[ \t]*\\}|(\\\\[ij](?!\\p{L})|\\p{L}))|\\\\([urHvdckb])(?:[ \t]*\\{[ \t]*(\\\\[ij]|\\p{L})[ \t]*\\}|[ \t]+(\\\\[ij](?!\\p{L})|\\p{L}))" s
                     (lambda (_all sign a b name c d) (accented (or sign name) (or a b c d)))))
  (define named
    (regexp-replace* #px"\\\\([A-Za-z]+)[ \t]*(?:\\{\\})?|\\\\([^A-Za-z])" marked
                     (lambda (all name sign)
                       (cond [sign (if (string=? sign "\\") " " sign)]
                             [(hash-ref letters name #f) => values]
                             [(member name '("emph" "textit" "textbf" "textsc" "textrm" "texttt" "textsuperscript" "textsubscript" "mkbibemph" "mkbibquote" "enquote" "url" "it" "bf" "em" "sc" "relax" "noopsort" "mathrm" "ensuremath" "text")) ""]
                             [else name]))))
  (for/fold ([t (regexp-replace* #px"(?<!\\\\)[{}$]" named "")]) ([p (in-list '((#px"---" "\u2014") (#px"--" "\u2013") (#px"``" "\u201C") (#px"''" "\u201D") (#px"~" "\u00A0")))])
    (regexp-replace* (first p) t (second p))))

;; ------------------------------------------------------------------------------------------------ CSL

(define types (hash "article-journal" "article" "article-magazine" "article" "article-newspaper" "article" "chapter" "incollection" "paper-conference" "inproceedings" "webpage" "online" "post-weblog" "online"))
(define (read-csl text)
  (define all (read-json text))
  (for*/list ([e (in-list (if (list? all) all '()))] #:when (and (hash? e) (hash-ref e "id" #f)))
    (define (words k) (define v (hash-ref e k #f)) (cond [(string? v) (string-join (string-split (regexp-replace* #px"</?(?:i|b|sub|sup|span)(?: [^>]*)?>" v "")))] [(number? v) (number->string v)] [else #f]))
    (define (field name k) (let ([w (words k)]) (if (and w (not (string=? w ""))) (list (cons name w)) '())))
    (define (names k)
      (for/list ([p (in-list (let ([v (hash-ref e k #f)]) (if (list? v) v '())))] #:when (hash? p))
        (define (part k) (let ([v (hash-ref p k "")]) (if (string? v) v "")))
        (if (hash-ref p "literal" #f) (person (part "literal") "")
            (person (string-trim (string-append (part "non-dropping-particle") " " (part "family"))) (string-trim (string-append (part "given") " " (part "dropping-particle")))))))
    (define-values (authors editors) (values (names "author") (names "editor")))
    (define type (or (words "type") ""))
    (define year
      (let* ([issued (hash-ref e "issued" #f)] [parts (and (hash? issued) (hash-ref issued "date-parts" #f))] [y (and (pair? parts) (pair? (first parts)) (first (first parts)))])
        (cond [(number? y) (list (cons "year" (number->string y)))] [(string? y) (list (cons "year" y))]
              [(and (hash? issued) (for/or ([k (in-list '("raw" "literal"))]) (let ([v (hash-ref issued k #f)]) (and (string? v) v)))) => (lambda (w) (list (cons "year" (let ([m (regexp-match #px"[0-9]{4}" w)]) (if m (first m) w)))))]
              [else '()])))
    (work (let ([id (hash-ref e "id")]) (if (string? id) id (format "~a" id))) (hash-ref types type type) (if (null? authors) editors authors) (and (null? authors) (pair? editors))
          (make-immutable-hash
           (append (field "title" "title") (field (if (regexp-match? #px"^(?:chapter|paper-conference|entry)" type) "booktitle" "journaltitle") "container-title") (field "publisher" "publisher") (field "volume" "volume") (field "number" "issue")
                   (field "pages" "page") (field "edition" "edition") year (let ([w (words "DOI")]) (if w (list (cons "doi" (bare-doi w))) '())) (field "url" "URL"))))))

;; -> lists, hashes by name, strings, numbers, #t, #f or 'null; or #f for what is no JSON
(define (read-json s)
  (define end (string-length s))
  (define (skip i) (cdr (first (regexp-match-positions #px"^[ \t\r\n]*" s i))))
  (define (at? i c) (and (< i end) (char=? (string-ref s i) c)))
  (let/ec give-up
    (define (value i0)                 ; -> the value and where it ends
      (define i (skip i0))
      (cond
        [(at? i #\{) (items (add1 i) #\} (hash) (lambda (i all) (define-values (k after) (value i)) (define colon (skip after)) (unless (and (string? k) (at? colon #\:)) (give-up #f))
                                                  (define-values (v stop) (value (add1 colon))) (values stop (hash-set all k v))))]
        [(at? i #\[) (define-values (all stop) (items (add1 i) #\] '() (lambda (i all) (define-values (v stop) (value i)) (values stop (cons v all))))) (values (reverse all) stop)]
        [(regexp-match #px"^\"((?:[^\"\\\\]|\\\\.)*)\"" s i) => (lambda (m) (values (string-of (second m)) (+ i (string-length (first m)))))]
        [(regexp-match #px"^(?:-?[0-9][-+.eE0-9]*|true|false|null)" s i) => (lambda (m) (values (case (first m) [("true") #t] [("false") #f] [("null") 'null] [else (or (string->number (first m)) (give-up #f))]) (+ i (string-length (first m)))))]
        [else (give-up #f)]))
    (define (items i0 closing none add)
      (let loop ([i (skip i0)] [all none])
        (cond [(at? i closing) (values all (add1 i))]
              [else (define-values (stop more) (add i all))
                    (define next (skip stop))
                    (cond [(at? next #\,) (loop (skip (add1 next)) more)] [(at? next closing) (values more (add1 next))] [else (give-up #f)])])))
    (define-values (its _stop) (value 0))
    its))
(define (string-of raw)
  (define (code h) (string->number h 16))
  (regexp-replace* #px"\\\\u[dD]([89abAB][0-9a-fA-F]{2})\\\\u[dD]([c-fC-F][0-9a-fA-F]{2})|\\\\u([0-9a-fA-F]{4})|\\\\(.)" raw
                   (lambda (_all high low one sign)
                     (cond [high (string (integer->char (+ #x10000 (* 1024 (- (code (string-append "d" high)) #xD800)) (- (code (string-append "d" low)) #xDC00))))]
                           [one (define n (code one)) (if (<= #xD800 n #xDFFF) "\uFFFD" (string (integer->char n)))]
                           [else (case sign [("n") "\n"] [("t") "\t"] [("r") "\r"] [("b" "f") ""] [else sign])]))))
