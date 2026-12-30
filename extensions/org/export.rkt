#lang rackmac/part
;; An Org file as Markdown, for somebody without Org, and from that as a Word file or a web page (exports.rkt). What goes along and what stays out is as in Emacs's own export, by
;; `#+OPTIONS:`, the tags `noexport` and `export`, and `:exports` of a block. Nothing is run. The files that `#+INCLUDE:` names it is given (include.rkt). It knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt" "edits.rkt" "links.rkt" "code.rkt" "export-parts.rkt" "citations.rkt")
(provide (struct-out exported) org->markdown)

;; character: name -> string or #f. for: 'markdown or 'pages. file: what gives the files that this one includes (include.rkt).
(define (org->markdown d character #:for [for 'markdown] #:file [file (lambda (_name _from) "is not read here")])
  (define-values (j title not-there) (begin-export d character for file))
  (define titled? (and title (on? j "title")))
  (define (shown key usual) (and (not (equal? (option j key usual) "nil")) (keyword-words (job-s j) key)))
  (define about (filter (lambda (w) (and w (not (string=? w "")))) (list (shown "author" "t") (shown "email" "nil") (shown "date" "t"))))
  (define subtitle (keyword-words (job-s j) "subtitle"))
  (define top
    (append (if titled? (list (list (string-append "# " (words-of j title)))) '())
            (if (and titled? subtitle (not (string=? subtitle ""))) (list (list (string-append "**" (words-of j subtitle) "**"))) '())
            (if (pair? about) (list (list (string-join (for/list ([w (in-list about)]) (words-of j w)) ", "))) '())))
  (define body (sections j (if titled? 1 0)))
  (define notes (footnotes j))
  (define all (apart (append top body notes)))
  (exported (string-append (string-join all "\n") (if (null? all) "" "\n")) (and title (plain-words j title)) (left-out j not-there)))

(define (sections j deeper)
  (define-values (first-ones parts) (outline-of j))
  (define (all-of p) (append (list (list (heading-line j (part-heading p) (+ (part-depth p) deeper)))) (blocks j (part-elements p)) (append* (map all-of (part-parts p)))))
  (append (blocks j first-ones) (append* (map all-of parts))))

(define (heading-line j h [depth #f])
  (define-values (_level state priority tags _comment) (apply values (node-facts h)))
  (define words (heading-words j h))
  (define all
    (string-join
     (filter (lambda (w) (not (string=? w "")))
             (list (if (and state (on? j "todo")) (if (eq? (job-for j) 'pages) (string-append "**" (escaped state) "**") (escaped state)) "")
                   (if (and priority (asked? j "pri")) (format "[\\#~a]" (if (> priority 64) (string (integer->char priority)) priority)) "")
                   words
                   (if (and (pair? tags) (on? j "tags")) (string-append ":" (string-join (map escaped tags) ":") ":") "")))
     " "))
  (if (or (not depth) (<= depth 6)) (string-append (make-string (or depth 1) #\#) " " all) (string-append "**" all "**")))
(define (heading-words j h)
  (define-values (at to) (title-place j h))
  (string-replace (if at (inlines j at to (title-parts h)) "") "\n" " "))

;; ------------------------------------------------------------------------------------------------ blocks

;; A block is a list of lines. What stands one after another has an empty line between.
(define (apart blocks) (if (null? blocks) '() (append (first blocks) (append* (for/list ([b (in-list (rest blocks))]) (cons "" b))))))
(define between '("<!-- -->"))         ; keeps two lists apart, which would be one

(define (blocks j nodes)
  (define hidden (hidden-results j nodes))
  (let loop ([nodes (filter (lambda (n) (not (memq n hidden))) nodes)] [before #f])
    (cond
      [(null? nodes) '()]
      [else
       (define n (first nodes))
       (define its (filter pair? (block j n)))
       (define kind (and (eq? (node-type n) 'plain-list) (if (equal? (node-facts n) '(ordered)) 'ordered 'bullets)))
       (append (if (and kind (eq? before kind)) (list between) '()) its (loop (rest nodes) (if (null? its) before kind)))])))

(define (block j n)                    ; -> list of blocks
  (define s (job-s j))
  (define kids (node-children n))
  (define-values (from to) (values (node-inside n) (node-inside-end n)))
  (case (node-type n)
    [(paragraph) (if (or (on? j "<") (not (only-dates? s n))) (paragraph j n) '())]
    [(plain-list) (list (list-lines j n))]
    [(quote-block) (let ([its (apart (blocks j kids))]) (if (null? its) '() (list (for/list ([l (in-list its)]) (if (string=? l "") ">" (string-append "> " l))))))]
    [(center-block special-block dynamic-block) (blocks j kids)]
    [(drawer) (if (drawer-shown? j n) (blocks j kids) '())]
    [(src-block)
     (define exports (exports-of j n))
     (if (member exports '("results" "none")) '() (with-caption j n (list (fenced ((job-code j) n) (or (and (pair? (node-facts n)) (first (node-facts n))) "")))))]
    [(example-block) (list (fenced (block-lines s n) ""))]
    [(fixed-width)
     (if (on? j ":")
         (list (fenced (fixed-lines s n) ""))
         '())]
    [(verse-block) (list (verse j n))]
    [(table) (if (on? j "|") (if (equal? (node-facts n) '(org)) (with-caption j n (table j n)) (list (fenced (element-lines s n) ""))) '())]
    [(horizontal-rule) (list (list "***"))]
    [(latex-environment) (if (eq? (job-for j) 'markdown) (list (append (list "$$") (element-lines s n) (list "$$"))) (list (fenced (element-lines s n) "")))]
    [(export-block)
     (cond [(raw? j (export-kind s n)) (let ([its (filter (lambda (l) (not (string=? l ""))) (block-lines s n))]) (if (null? its) '() (list its)))]
           [else '()])]
    [(keyword)
     (define-values (key words) (apply values (node-facts n)))
     (cond [(raw? j (string-downcase key)) (list (list words))]
           [(string-ci=? key "print_bibliography") (map (lambda (p) (list (at-start (pieces-words j p #f)))) (list-pieces (job-sources j)))]
           [else '()])]
    [(planning) (if (asked? j "p") (list (list (escaped (string-trim (substring s (node-begin n) (node-end n)))))) '())]
    [(clock) (if (asked? j "c") (list (list (escaped (string-trim (substring s (node-begin n) (node-end n)))))) '())]
    [(property-drawer) (if (asked? j "prop") (list (fenced (for/list ([p (in-list kids)]) (string-append (first (node-facts p)) ": " (second (node-facts p)))) "")) '())]
    [else '()]))                       ; a comment, a definition of a footnote, a line for the diary
;; What is written for one format goes there as it is.
(define (raw? j kind) (member kind (if (eq? (job-for j) 'markdown) '("markdown" "md" "html") '("markdown" "md"))))

(define (fenced lines language)
  (define longest (apply max 2 (map string-length (append* (for/list ([l (in-list lines)]) (regexp-match* #rx"`+" l))))))
  (define fence (make-string (add1 longest) #\`))
  (append (list (string-append fence (regexp-replace* #px"[`\\s]" language ""))) lines (list fence)))
(define (with-caption j n its)
  (define words (and (pair? its) (caption-of (job-s j) n)))
  (if (and words (not (string=? words ""))) (cons (list (string-append "*" (words-of j words) "*")) its) its))

(define (paragraph j n)
  (define picture (only-picture j n))
  (define caption (and picture (caption-of (job-s j) n)))
  (define words (if caption
                    (string-append "![" (escaped (plain-words j caption)) "](" (address-words picture) ")")
                    (inlines j (node-inside n) (node-inside-end n) (node-children n))))
  (define lines (string-split (regexp-replace #px"(?<!\\\\)\\\\\n\\s*$" words "") "\n"))
  (define its (if (null? lines) '() (list (for/list ([l (in-list lines)]) (at-start (string-trim l #px"[ \t]+"))))))
  ;; What a picture is called shows in no Word file and on no page
  (if (and caption (eq? (job-for j) 'pages)) (append its (list (list (string-append "*" (words-of j caption) "*")))) its))

(define (verse j n)
  (define s (job-s j))
  (define words (inlines j (node-inside n) (node-inside-end n) (node-children n) #:lines? #t))
  (define lines (string-split (string-trim words "\n") "\n" #:trim? #f))
  (for/list ([l (in-list lines)] [i (in-naturals 1)])
    (define m (regexp-match #px"^([ \t]*)(.*?)\\\\?$" l))
    (define its (string-append (string-append* (make-list (string-length (second m)) "\u00A0")) (at-start (third m))))
    (cond [(= i (length lines)) its] [(string=? its "") "\u00A0\\"] [else (string-append its "\\")])))

;; ---- lists

(define (list-lines j n)
  (define ordered? (equal? (node-facts n) '(ordered)))
  (define-values (lines _number)
    (for/fold ([lines '()] [number 1]) ([i (in-list (node-children n))])
      (define start (and ordered? (third (node-facts i))))
      (define its (or start number))
      (define again? (and start (pair? lines) (not (= start number))))       ; Markdown counts by itself but for the first
      (values (append lines (if again? (append (list "") between (list "")) '()) (item-lines j i (if ordered? (format "~a. " its) "- "))) (add1 its))))
  lines)
(define (item-lines j i mark)
  (define s (job-s j))
  (define box-state (second (node-facts i)))
  (define kids (node-children i))
  (define-values (tags elements) (splitf-at kids (lambda (k) (< (node-begin k) (or (node-inside i) (node-end i))))))
  (define tag (item-tag s i))
  (define about (if tag (string-append "**" (string-replace (inlines j (car tag) (cdr tag) tags) "\n" " ") ":**") ""))
  (define its (blocks j elements))
  (define words? (and (pair? elements) (eq? (node-type (first elements)) 'paragraph)))
  (define box-words (case box-state [(on) "[x] "] [(off) "[ ] "] [(trans) "[-] "] [else ""]))
  (define head (string-append box-words about))
  (define all
    (cond [(string=? head "") its]
          [(and words? (pair? its)) (cons (cons (string-append head (if tag " " "") (first (first its))) (rest (first its))) (rest its))]
          [else (cons (list (string-trim head)) its)]))
  (define lines (close-lists all))
  (define room (make-string (string-length mark) #\space))
  (if (null? lines)
      (list (string-trim mark))
      (cons (string-append mark (first lines)) (for/list ([l (in-list (rest lines))]) (if (string=? l "") "" (string-append room l))))))
;; A list right under the words of its item has no empty line before it, or the words would stand apart from it as a paragraph.
(define (close-lists all)
  (cond [(null? all) '()]
        [(and (pair? (rest all)) (regexp-match? #px"^(?:- |1[.] )" (first (second all))) (not (regexp-match? #px"^(?:- |[0-9]+[.] |```|[|]|>|<!)" (first (first all)))))
         (append (first all) (apart (rest all)))]
        [else (apart all)]))

;; ---- tables

(define (table j n)
  (define-values (kept sides _lines) (table-shape j n))
  (define (cells? r) (not (eq? r 'rule)))
  (define (words-in c) (if (node-inside c) (string-trim (string-replace (inlines j (node-inside c) (node-inside-end c) (node-children c) #:cell? #t) "\n" " ")) ""))
  (define wide (length sides))
  (define-values (head body)
    (let*-values ([(all) (dropf kept (lambda (r) (eq? r 'rule)))] [(first-ones others) (splitf-at all cells?)])
      (if (ormap cells? others) (values first-ones (filter cells? others)) (values '() first-ones))))
  (define (line cells) (string-append "| " (string-join cells " | ") " |"))
  (define (padded r) (append (map words-in r) (make-list (- wide (length r)) "")))
  (cond
    [(or (zero? wide) (null? kept)) '()]
    [else
     (define top (if (null? head) (make-list wide "") (for/list ([i (in-range wide)]) (string-join (filter (lambda (w) (not (string=? w ""))) (for/list ([r (in-list head)]) (list-ref (padded r) i))) "<br>"))))
     (list (append (list (line top) (line (for/list ([x (in-list sides)]) (case x [("r") "---:"] [("c") ":---:"] [else "---"]))))
                   (for/list ([r (in-list body)]) (line (padded r)))))]))

;; ---- footnotes: those that something exported leads to, in the order of their marks

(define (footnotes j)
  (define definitions (for/hash ([d (in-list (reverse (nodes-of (job-tree j) 'footnote-definition)))]) (values (first (node-facts d)) d)))
  (let loop ([done 0])
    (define met (reverse (unbox (job-notes j))))
    (cond
      [(>= done (length met)) '()]
      [else
       (define its (list-ref met done))
       (define n (cdr its))
       (define there
         (cond [(and (node? n) (eq? (node-type n) 'citation)) (list (list (string-append (ended (pieces-words j (citation-pieces (job-sources j) (read-citation (job-s j) n)) #f n)))))]
               [(node? n) (list (list (inlines j (node-inside n) (node-inside-end n) (node-children n))))]
               [else (define d (hash-ref definitions n #f)) (if d (blocks j (node-children d)) '())]))
       ;; In a note of Rackmac a footnote is one paragraph
       (define lines (cond [(eq? (job-for j) 'markdown) (apart there)]
                           [else (define all (filter (lambda (l) (not (string=? l ""))) (append* (for/list ([b (in-list there)]) (reverse (cons (string-append (last b) "\\") (rest (reverse b))))))))
                                 (for/list ([l (in-list all)] [i (in-naturals 1)]) (if (= i (length all)) (substring l 0 (sub1 (string-length l))) (string-trim l #px"[ \t]+" #:right? #f)))]))
       (define first-line (string-append "[^" (number->string (add1 done)) "]:"))
       (cons (if (null? lines) (list first-line)
                 (cons (string-append first-line " " (first lines)) (for/list ([l (in-list (rest lines))]) (if (string=? l "") "" (string-append "    " l)))))
             (loop (add1 done)))])))

;; ------------------------------------------------------------------------------------------------ words

;; What stands from `from` to `to`, where `kids` are the objects in it.
(define (inlines j from to kids #:cell? [cell? #f] #:lines? [lines? #f] #:linked? [linked? #f])
  (define s (job-s j))
  (define-values (parts at)
    (for/fold ([parts '()] [at (or from 0)]) ([n (in-list kids)] #:when (and from (>= (node-begin n) at) (<= (node-end n) to)))
      (define end (- (node-end n) (node-blank n)))
      (define its (object j n end cell? linked?))
      (values (list* (if (string=? its "") "" (substring s end (node-end n))) its (words j (substring s at (node-begin n)) cell? lines?) parts) (node-end n))))
  (define all (string-append* (reverse (if from (cons (words j (substring s at to) cell? lines?) parts) parts))))
  (define closed (regexp-replace* #px"(?<!\\\\)(\\[\\^[0-9]+\\])(?=[(:]|\\[(?!\\^))" (notes-placed all) "\\1\\\\"))       ; or the mark of a footnote would be the words of a link
  (if lines? closed (regexp-replace* #px"[ \t]*\r?\n[ \t]*" closed "\n")))

(define (words j text cell? _lines?)
  (define nice (if (on? j "-")
                   (for/fold ([t text]) ([p (in-list '((#px"\\\\-" "\u00AD") (#px"---(?=[^-])" "\u2014") (#px"--(?=[^-])" "\u2013") (#px"[.]{3}" "\u2026")))]) (regexp-replace* (first p) t (second p)))
                   text))
  (define its (escaped (string-replace nice "\r\n" "\n")))
  (define breaks (if (asked? j "\\n") (string-replace its "\n" "\\\n") its))
  (if cell? (string-replace breaks "|" "\\|") breaks))

;; Text that Markdown reads as nothing else.
(define (escaped text)
  (define marks (regexp-replace* #px"\\\\(?=[!-/:-@[-`{-~\n]|$)|[*`~]|\\[(?=[\\[^]|$)|\\](?=[(\\[:])|<(?=[A-Za-z/!?]|$)" text "\\\\&"))
  (define lines (regexp-replace* #px"(?<!\\p{L}|\\p{N})_|_(?!\\p{L}|\\p{N})" marks "\\\\_"))
  (regexp-replace* #px"#(?=\\p{L}|\\p{N}|#|$)" (regexp-replace* #px"&(?=#?[A-Za-z0-9]+;)" lines "\\\\\\&") "\\\\#"))
;; ... at the start of a line.
(define (at-start l)
  (cond [(regexp-match? #px"^\\[[ xX]\\]" l) (string-append "\\" l)]
        [(regexp-match? #px"^(?:[-+](?:[ \t]|$)|[-=:>]|#)" l) (if (regexp-match? #px"^:[^-]" l) l (string-append "\\" l))]
        [(regexp-match #px"^([0-9]{1,9})([.)])(?=[ \t]|$)" l) => (lambda (m) (string-append (second m) "\\" (substring l (string-length (second m)))))]
        [else l]))
(define (words-of j text)              ; a title, an author, a caption: text with marks that stands on a line `#+KEY:`
  (define d (read-document (string-append text "\n") (org-text-settings (job-d j))))
  (define p (findf (lambda (n) (eq? (node-type n) 'paragraph)) (append* (map node-children (node-children (org-text-tree d))))))
  (if p (string-trim (string-replace (inlines (with-text j (org-text-text d) d) (node-inside p) (node-inside-end p) (node-children p)) "\n" " ")) (escaped text)))
(define (plain-words j text) (regexp-replace* #px"\\\\([!-/:-@[-`{-~])" (regexp-replace* #px"(?<!\\\\)[*`~]+|</?(?:u|sub|sup)>" (words-of j text) "") "\\1"))

(define (code-words text cell?)
  (define its (regexp-replace* #px"\\s*\r?\n\\s*" text " "))
  (define runs (map string-length (regexp-match* #rx"`+" its)))
  (define fence (let find ([n 1]) (if (memv n runs) (find (add1 n)) (make-string n #\`))))
  (define pad (if (regexp-match? #px"^`|`$" its) " " ""))
  (string-append fence pad (if cell? (string-replace its "|" "\\|") its) pad fence))

(define (object j n end cell? linked?)
  (define s (job-s j))
  (define raw (substring s (node-begin n) end))
  (define (within) (if (node-inside n) (inlines j (node-inside n) (node-inside-end n) (node-children n) #:cell? cell? #:linked? linked?) ""))
  (define (marked before after) (if (on? j "*") (string-append before (within) after) (words j raw cell? #f)))
  (define (plainly) (words j raw cell? #f))
  (case (node-type n)
    [(bold) (marked "**" "**")]
    [(italic) (if (ormap (lambda (k) (eq? (node-type k) 'italic)) (node-children n)) (marked "_" "_") (marked "*" "*"))]   ; ** would be bold
    [(underline) (marked "<u>" "</u>")]
    [(strike-through) (marked "~~" "~~")]
    [(verbatim code) (code-words (substring raw 1 (sub1 (string-length raw))) cell?)]
    [(subscript superscript)
     (define braces? (regexp-match? #px"^.\\{" raw))
     (define tag (if (eq? (node-type n) 'subscript) "sub" "sup"))
     (if (or (not (on? j "^")) (and (equal? (option j "^" "t") "{}") (not braces?)))
         (string-append (escaped-mark (substring raw 0 1)) (if (node-inside n) (string-append (words j (substring s (add1 (node-begin n)) (node-inside n)) cell? #f) (within) (words j (substring s (node-inside-end n) end) cell? #f)) (words j (substring raw 1) cell? #f)))
         (string-append "<" tag ">" (if (node-inside n) (within) (words j (regexp-replace* #px"^[{]|[}]$" (substring raw 1) "") cell? #f)) "</" tag ">"))]
    [(line-break) (if cell? "<br>" "\\\n")]
    [(link) (link-words j n raw cell? linked?)]
    [(footnote-reference) (if (on? j "f") (format "[^~a]" (note-number j (first (node-facts n)) n)) "")]
    [(entity latex-fragment) (entity-words j n raw cell?)]
    [(timestamp) (plainly)]
    [(statistics-cookie) (if (on? j "stat") (plainly) "")]
    [(target) ""]
    [(radio-target) (within)]
    [(export-snippet) (if (raw? j (string-downcase (first (node-facts n)))) (regexp-replace #px"@@$" (regexp-replace #px"^@@[^:]+:" raw "") "") "")]
    [(inline-src-block inline-babel-call)
     (define code (inline-code j raw end))
     (if code (code-words code cell?) "")]
    [(citation) (citation-words j n cell?)]
    [else (plainly)]))                 ; a macro that nobody knows
(define (citation-words j n cell?)
  (define s (job-s j))
  (define its (read-citation s n))
  (define way (if (string=? (cited-name its) "") (sources-way (job-sources j)) (cited-name its)))
  (cond [(and (string=? way "note") (not (in-note? j n))) (as-note (format "[^~a]" (note-number j #f n)))]
        [else (pieces-words j (citation-pieces (job-sources j) its) cell? n)]))
;; What citations.rkt gives, with the marks of Markdown
(define (pieces-words j pieces cell? [n #f])
  (string-append*
   (for/list ([p (in-list (joined-pieces (job-s j) pieces))])
     (cond [(string? p) (words j p cell? #f)]
           [else (case (first p)
                   [(emphasis) (string-append "*" (words j (second p) cell? #f) "*")]
                   [(address) (string-append "<" (regexp-replace* #px"[<>\\s]" (second p) "") ">")]
                   [else (string-replace (inlines j (second p) (third p) (node-children (or (fourth p) n)) #:cell? cell?) "\n" " ")])]))))
(define (escaped-mark c) (if (string=? c "_") "\\_" c))

(define (entity-words j n raw cell?)
  (define m (regexp-match #px"^\\\\([A-Za-z]+[0-9]*)(\\{\\})?$" raw))
  (define its (and m (on? j "e") ((job-character j) (second m))))
  (define formula (or (regexp-match #px"^\\$\\$(.*)\\$\\$$" raw) (regexp-match #px"^\\$(.*)\\$$" raw) (regexp-match #px"^\\\\[(](.*)\\\\[)]$" raw) (regexp-match #px"^\\\\\\[(.*)\\\\\\]$" raw)))
  (cond [its (escaped its)]
        [(regexp-match? #px"^\\\\_ +$" raw) (string-append* (make-list (- (string-length raw) 2) "\u2002"))]
        [formula (cond [(not (eq? (job-for j) 'markdown)) (code-words (string-trim (second formula)) cell?)]
                       [(regexp-match? #px"^(?:\\$\\$|\\\\\\[)" raw) (string-append "$$" (second formula) "$$")]
                       [else (string-append "$" (second formula) "$")])]
        [else (words j raw cell? #f)]))
;; An address as Markdown takes it.
(define (address-words a)
  (define its (regexp-replace* #px"[<>\\\\]|\\s+" a (lambda (c) (case c [("<") "%3C"] [(">") "%3E"] [("\\") "\\\\"] [else "%20"]))))
  (if (regexp-match? #px"[()]" its) (string-append "<" its ">") its))

(define (link-words j n raw cell? linked?)
  (define s (job-s j))
  (define address (link-address j n))
  (define radio? (memq 'radio (node-facts n)))
  (define its-words (and (node-inside n) (inlines j (node-inside n) (node-inside-end n) (node-children n) #:cell? cell? #:linked? #t)))
  (define only-words (and its-words (null? (node-children n)) (substring s (node-inside n) (node-inside-end n))))
  (define file (regexp-match #px"^(?i:file(?:[+](?:sys|emacs))?):(.*?)(?:::(.*))?$" address))
  (define path (cond [file (second file)] [(regexp-match #px"^((?:[.]{0,2}|~)/.*?)(?:::(.*))?$" address) => second] [else #f]))
  (define (to where shown) (if linked? shown (string-append "[" shown "](" (address-words where) ")")))
  (define (written a) (if cell? (string-replace a "|" "\\|") a))
  (cond
    [radio? (or its-words (words j raw cell? #f))]
    [(and (not its-words) (picture-file address)) => (lambda (p) (string-append "![](" (written (address-words p)) ")"))]
    [(and only-words (picture-file only-words)) => (lambda (p) (to (written (or path address)) (string-append "![](" (written (address-words p)) ")")))]
    [(and path (not (string=? path ""))) (to (written path) (or its-words (words j path cell? #f)))]
    [(regexp-match? #px"^(?i:https?|ftp|mailto|doi|news|irc):" address)
     (define where (regexp-replace #px"^(?i:doi:)" address "https://doi.org/"))
     (cond [its-words (to (written where) its-words)]
           [(or linked? (regexp-match? #px"[\\s<>|]" where) (not (string=? where address))) (to (written where) (escaped address))]
           [else (string-append "<" where ">")])]
    [(regexp-match? #px"^(?i:help|shell|elisp|info|gnus|shortdoc|w3m|bbdb|bibtex|docview|mhe|rmail|eww):" address) (or its-words (words j address cell? #f))]
    [else (here-words j address its-words cell? to)]))
;; To a place in this file: a heading has an address in Markdown, and what else there is has only words.
(define (here-words j address its-words cell? to)
  (define s (job-s j))
  (define tree (job-tree j))
  (define at (place-of (job-d j) s tree address))
  (define h (and (number? at) (findf (lambda (h) (= (node-begin h) at)) (nodes-of tree 'headline))))
  (cond [h (define line (heading-line j h))
           (define shown (or its-words (let ([w (heading-words j h)]) (if (string=? w "") "(no title)" w))))
           (if (regexp-match? #px"^#" line) (to (string-append "#" (slug (without-marks (regexp-replace #px"^#+ " line "")))) shown) shown)]
        [else (or its-words (words j (regexp-replace #px"^(?:#|[*]+)" address "") cell? #f))]))
(define (without-marks w)
  (regexp-replace* #px"\\\\([!-/:-@[-`{-~])" (regexp-replace* #px"</?(?:u|sub|sup)>|(?<!\\\\)(?:[*`]+|~~)" (regexp-replace* #px"(?<!\\\\)!?\\[([^]\\\\]*)\\]\\([^)]*\\)" (regexp-replace* #px"\\[\\^[0-9]+\\]" w "") "\\1") "") "\\1"))
(define (slug w)                       ; as GitHub and Rackmac's notes name a heading
  (list->string (for/list ([c (in-string (string-foldcase (string-trim w)))] #:when (or (memv c '(#\space #\- #\_)) (char-alphabetic? c) (char-numeric? c))) (if (char=? c #\space) #\- c))))
