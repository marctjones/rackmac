#lang rackmac/part
;; What `[cite:@key]` and `#+PRINT_BIBLIOGRAPHY:` say in an export, from the files that `#+BIBLIOGRAPHY:` names. `#+CITE_EXPORT:` says how: authors and years, numbers, or notes; or for
;; LaTeX a package that does it, natbib or biblatex. What is written is given as pieces, and each format puts its own marks at them. It knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt" "edits.rkt" "bibliography.rkt")
(provide (struct-out sources) (struct-out cited) (struct-out reference) sources-of with-cited read-citation citation-pieces list-pieces joined-pieces as-note notes-placed ended)

;; engine: 'text, or for LaTeX 'natbib, 'biblatex or 'bibtex. look: of the list, "author-year", "numeric" or what the package calls its style. way: of a citation, or #f. files: the names of the
;; bibliographies. works: key -> work. marks: key -> (cons number letter) for each work in the list, in its order. listed: those works. missing: a box of what was not there.
(struct sources (engine look way files works listed marks missing))
;; name: "" or what stands after `cite/`, in full: "author", "noauthor", "nocite", "text", "note", "numeric" or another. bare?, caps?, full?: after the second stroke.
;; prefix, suffix: (cons from to) of the words around all, or #f.
(struct cited (name bare? caps? full? prefix references suffix))
(struct reference (key prefix suffix node))

;; -> how the file cites. file: as in include.rkt.
(define (sources-of s kind file)
  (define missing (box '()))
  (define (lines key) (regexp-match* (pregexp (string-append "(?mi:^[ \t]*#\\+" key ":[ \t]*([^\r\n]*?)[ \t]*\r?$)")) s #:match-select second))
  (define asked (let ([its (lines "cite_export")]) (if (null? its) '() (regexp-match* #px"\"[^\"]*\"|\\S+" (last its)))))
  (define-values (name look way) (values (if (pair? asked) (first asked) "basic") (and (> (length asked) 1) (string-trim (second asked) "\"")) (and (> (length asked) 2) (string-trim (third asked) "\""))))
  (define engine (if (and (eq? kind 'latex) (member name '("natbib" "biblatex" "bibtex"))) (string->symbol name) 'text))
  (define files (remove-duplicates (map (lambda (w) (string-trim w "\"")) (lines "bibliography"))))
  (when (and (eq? engine 'text) (string=? name "csl") look)
    (set-box! missing (list (format "the style \u201C~a\u201D for sources, which is not read here" look))))
  (define works
    (for*/fold ([all (hash)]) ([f (in-list (if (and (eq? engine 'text) (regexp-match? #px"\\[cite|(?i:#\\+print_bibliography:)" s)) files '()))])
      (define its (or (for*/or ([from (in-list (cons #f (range 1 20)))] [its (in-value (file f from))] #:when (pair? its)) its) (file f #f)))      ; an included file can name it, too
      (cond [(string? its) (set-box! missing (cons (format "the file \u201C~a\u201D, which ~a" f its) (unbox missing))) all]
            [else (for/fold ([all all]) ([w (in-list (read-bibliography f (cdr its)))]) (if (hash-has-key? all (work-key w)) all (hash-set all (work-key w) w)))])))
  (unless (eq? engine 'text)
    (for ([f (in-list files)] #:when (regexp-match? #px"(?i:[.]json)$" f)) (set-box! missing (cons (format "the bibliography \u201C~a\u201D, which programs for LaTeX do not read" f) (unbox missing)))))
  (define basic? (eq? engine 'text))
  (define numeric? (equal? look "numeric"))
  (sources engine (if basic? (if numeric? "numeric" "author-year") look) (if basic? (or (and way (full-name way)) (if numeric? "numeric" "")) way)
           (filter (lambda (f) (not (regexp-match? #px"(?i:[.]json)$" f))) files) works '() (hash) missing))

;; keys: of all works that are cited. Which stand in the list, and by which number and letter: two works of the same people in one year are told apart by "a" and "b".
(define (with-cited c keys)
  (define works (sources-works c))
  (define its (if (member "*" keys) (hash-values works) (filter values (map (lambda (k) (hash-ref works k #f)) (remove-duplicates keys)))))
  (when (eq? (sources-engine c) 'text)
    (for ([k (in-list (remove-duplicates keys))] #:unless (or (string=? k "*") (hash-ref works k #f)))
      (set-box! (sources-missing c) (append (unbox (sources-missing c)) (list (format "the source \u201C~a\u201D, which is in no bibliography that was read" k))))))
  (define listed (map cdr (sort (map (lambda (w) (cons (place-of-work w) w)) its) string<? #:key car)))
  (define (same w) (cons (short-names w #f) (hash-ref (work-fields w) "year" #f)))
  (define-values (marks _seen)
    (for/fold ([marks (hash)] [seen (hash)]) ([w (in-list listed)] [n (in-naturals 1)])
      (define before (hash-ref seen (same w) 0))
      (values (hash-set marks (work-key w) (cons n before)) (hash-set seen (same w) (add1 before)))))
  (define totals (for/fold ([all (hash)]) ([w (in-list listed)]) (hash-update all (same w) add1 0)))
  (sources (sources-engine c) (sources-look c) (sources-way c) (sources-files c) works listed
           (for/hash ([w (in-list listed)])
             (define m (hash-ref marks (work-key w)))
             (values (work-key w) (cons (car m) (if (> (hash-ref totals (same w)) 1) (letter (cdr m)) ""))))
           (sources-missing c)))
(define (letter n) (string-append (if (< n 26) "" (letter (sub1 (quotient n 26)))) (string (integer->char (+ 97 (remainder n 26))))))
(define (place-of-work w)              ; what the list is sorted by
  (define f (work-fields w))
  (define words (string-join (append (append* (for/list ([p (in-list (work-authors w))]) (list (person-family p) (or (person-given p) "")))) (list (hash-ref f "year" "") (hash-ref f "title" "") (work-key w))) "\u0001"))
  (regexp-replace* #px"\\p{M}" (string-normalize-nfd (string-foldcase words)) ""))

;; ------------------------------------------------------------------------------------------------ what a citation says

(define (full-name w) (case w [("a") "author"] [("na") "noauthor"] [("n") "nocite"] [("t") "text"] [("ft") "note"] [("nb") "numeric"] [("l") "locators"] [("author-year" "nil") ""] [else w]))
(define (read-citation s n)
  (define end (- (node-end n) (node-blank n) 1))
  (define style (string-split (or (first (node-facts n)) "") "/" #:trim? #f))
  (define variant (if (pair? (if (pair? style) (rest style) '())) (second style) ""))
  (define (either . all) (and (member variant all) #t))
  (define (range from to) (let ([m (regexp-match-positions #px"^[\\s;]*(.*?)[\\s;]*$" (string-replace (substring s from to) "\n" " "))]) (and (< (car (second m)) (cdr (second m))) (cons (+ from (car (second m))) (+ from (cdr (second m)))))))
  (define references
    (for/list ([r (in-list (node-children n))] #:when (eq? (node-type r) 'citation-reference))
      (define key (first (node-facts r)))
      (define at (+ (node-begin r) (car (first (regexp-match-positions (regexp-quote (string-append "@" key)) (substring s (node-begin r) (node-end r)))))))
      (reference key (range (node-begin r) at) (range (+ at 1 (string-length key)) (node-end r)) r)))
  (define opens (+ (node-begin n) (cdr (first (regexp-match-positions #px"^\\[cite[^:]*:" (substring s (node-begin n) end))))))
  (cited (full-name (if (pair? style) (first style) "")) (either "b" "bare" "bc" "bare-caps" "bf" "bare-full" "bcf" "bare-caps-full") (either "c" "caps" "bc" "bare-caps" "cf" "caps-full" "bcf" "bare-caps-full")
         (either "f" "full" "bf" "bare-full" "cf" "caps-full" "bcf" "bare-caps-full")
         (range opens (max opens (node-inside n))) references (range (min end (node-inside-end n)) end)))

;; -> list of pieces: a text, (list 'emphasis text), (list 'address text), or (list 'words from to node) for words of the file.
(define (citation-pieces c its)
  (define way (if (string=? (cited-name its) "") (sources-way c) (cited-name its)))
  (define bare? (cited-bare? its))
  (define (mark-of r) (hash-ref (sources-marks c) (reference-key r) #f))
  (define (work r) (hash-ref (sources-works c) (reference-key r) #f))
  (define (unknown r) (string-append "@" (reference-key r)))
  (define (names r first?) (if (work r) (names-pieces (work r) (and first? (cited-caps? its))) (list (unknown r))))
  (define (year r) (if (work r) (string-append (hash-ref (work-fields (work r)) "year" "n.d.") (cdr (mark-of r))) "n.d."))
  (define (before r) (let ([p (reference-prefix r)]) (if p (list (list 'words (car p) (cdr p) (reference-node r)) " ") '())))
  (define (after r) (let ([p (reference-suffix r)]) (if p (list 'comma (list 'words (car p) (cdr p) (reference-node r))) '())))
  (define references (cited-references its))
  (define (each between make) (add-between-all (for/list ([r (in-list references)] [i (in-naturals)]) (make r (= i 0))) between))
  (define (around pieces)              ; what stands before and after all
    (append (if (cited-prefix its) (list (list 'words (car (cited-prefix its)) (cdr (cited-prefix its)) #f) " ") '()) pieces
            (if (cited-suffix its) (list 'comma (list 'words (car (cited-suffix its)) (cdr (cited-suffix its)) #f)) '())))
  (define (in-round pieces) (if bare? pieces (append '("(") pieces '(")"))))
  (case way
    [("nocite") '()]
    [("author") (around (each "; " (lambda (r first?) (append (before r) (names r first?) (after r)))))]
    [("noauthor") (in-round (around (each "; " (lambda (r _f) (append (before r) (list (year r)) (after r))))))]
    [("text") (around (each "; " (lambda (r first?) (append (before r) (names r first?) (if (work r) (append (if bare? '(" ") '(" (")) (list (year r)) (after r) (if bare? '() '(")"))) (after r))))))]
    [("numeric") (in-round (around (each (if (ormap (lambda (r) (or (reference-prefix r) (reference-suffix r))) references) "; " ", ") (lambda (r _f) (append (before r) (list (if (mark-of r) (number->string (car (mark-of r))) (unknown r))) (after r))))))]
    [("note") (around (each "; " (lambda (r first?) (append (before r) (names r first?) (if (work r) (list " " (year r)) '()) (after r)))))]
    [else (in-round (around (each "; " (lambda (r first?) (append (before r) (names r first?) (if (work r) (list " " (year r)) '()) (after r))))))]))
(define (add-between-all lists between) (if (null? lists) '() (append (first lists) (append* (for/list ([l (in-list (rest lists))]) (cons between l))))))

(define (capital w) (if (string=? w "") w (string-append (string-upcase (substring w 0 1)) (substring w 1))))
(define (short-names w caps?)
  (define-values (named others?) (named-people w))
  (define all (map person-family named))
  (define its (cond [(null? all) #f] [(or others? (> (length all) 3)) (string-append (first all) " et al.")] [else (joined all)]))
  (and its (if caps? (capital its) its)))
(define (joined all) (case (length all) [(1) (first all)] [(2) (string-append (first all) " and " (second all))] [else (string-append (string-join (drop-right all 1) ", ") ", and " (last all))]))
(define (named-people w) (let ([named (filter person-given (work-authors w))]) (values named (< (length named) (length (work-authors w))))))
(define (names-pieces w caps?)
  (define names (short-names w caps?))
  (cond [names (list names)] [(hash-ref (work-fields w) "title" #f) => (lambda (t) (list (if (part-of-something? w) (string-append "\u201C" t "\u201D") (list 'emphasis t))))] [else (list (work-key w))]))
(define (part-of-something? w) (or (hash-ref (work-fields w) "journaltitle" #f) (hash-ref (work-fields w) "booktitle" #f)))

;; ------------------------------------------------------------------------------------------------ the list of sources

;; -> for each source its pieces
(define (list-pieces c)
  (define numeric? (string=? (sources-look c) "numeric"))
  (for/list ([w (in-list (sources-listed c))])
    (define f (work-fields w))
    (define mark (hash-ref (sources-marks c) (work-key w)))
    (define (field k) (hash-ref f k #f))
    (define-values (named others?) (named-people w))
    (define people
      (for/list ([p (in-list named)] [i (in-naturals)])
        (cond [(string=? (person-given p) "") (person-family p)] [(= i 0) (string-append (person-family p) ", " (person-given p))] [else (string-append (person-given p) " " (person-family p))])))
    (define names (cond [(null? people) #f] [others? (string-append (string-join people ", ") ", et al.")] [(= 2 (length people)) (string-append (first people) ", and " (second people))] [else (joined people)]))
    (define title (let ([t (field "title")]) (and t (if (field "subtitle") (string-append t ": " (field "subtitle")) t))))
    (define year (string-append (or (field "year") "n.d.") (cdr mark)))
    (define pages (and (field "pages") (regexp-replace* #px"(?<=[0-9])-(?=[0-9])" (field "pages") "\u2013")))
    (define title-pieces (cond [(not title) '()] [(part-of-something? w) (list (string-append "\u201C" (ended title) "\u201D"))] [else (list (list 'emphasis title) (if (regexp-match? #px"[.?!]$" title) "" "."))]))
    (define journal
      (cond [(field "journaltitle")
             => (lambda (t) (list " " (list 'emphasis t)
                                  (string-append (if (field "volume") (string-append " " (field "volume")) "") (if (field "number") (string-append " (" (field "number") ")") "") (if pages (string-append (if (or (field "volume") (field "number")) ": " ", ") pages) "") ".")))]
            [(field "booktitle")
             => (lambda (t) (list " In " (list 'emphasis t) (string-append (if (field "volume") (string-append ", vol. " (field "volume")) "") (if pages (string-append ", " pages) "") ".")))]
            [else '()]))
    (define edition (cond [(field "edition") => (lambda (e) (list " " (ended (cond [(regexp-match? #px"^[0-9]+$" e) (string-append (ordinal (string->number e)) " ed.")] [(regexp-match? #px"(?i:\\bed)" e) e] [else (string-append e " ed.")]))))] [else '()]))
    (define maker (let ([m (or (field "publisher") (field "howpublished"))]) (if m (list " " (ended m)) '())))
    (define address (cond [(field "doi") => (lambda (d) (list " " (list 'address (string-append "https://doi.org/" d))))] [(field "url") => (lambda (u) (list " " (list 'address u)))] [else '()]))
    (append (if numeric? (list (format "[~a] " (car mark))) '())
            (if names (list (string-append (if (work-editors? w) (string-append names (if (and (null? (rest named)) (not others?)) ", ed." ", eds.")) (ended names)) " " (ended year)) " ") '())
            title-pieces (if names '() (list " " (ended year))) edition journal maker address)))
(define (ended w) (if (regexp-match? #px"[.?!]$" w) w (string-append w ".")))
(define (ordinal n) (string-append (number->string n) (cond [(<= 11 (modulo n 100) 13) "th"] [else (case (modulo n 10) [(1) "st"] [(2) "nd"] [(3) "rd"] [else "th"])])))

;; ------------------------------------------------------------------------------------------------ for all formats

;; 'comma is one, unless the words of the file after it, in s, begin with a sign of their own.
(define (joined-pieces s pieces)
  (for/list ([p (in-list pieces)] [i (in-naturals 1)])
    (if (eq? p 'comma) (if (memv (string-ref s (second (list-ref pieces i))) (string->list ",;:.")) "" ", ") p)))
;; The mark of a note that stands for a citation goes right after the word before it and the sign that ends it, as English has it.
(define (as-note mark) (string-append "\uE000" mark "\uE001"))
(define (notes-placed words) (if (regexp-match? #rx"\uE000" words) (regexp-replace* #px"(?s:\\s*\uE000([^\uE001]*)\uE001([.,;:!?]*))" words "\\2\\1") words))
