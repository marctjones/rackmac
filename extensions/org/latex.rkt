#lang rackmac/part
;; An Org file as LaTeX, as Emacs writes it: numbered headings, a table of contents, tables and pictures that float when they have a caption. Nothing is run, and LaTeX is not started.
;; What goes along is said in export-parts.rkt. It knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt" "edits.rkt" "links.rkt" "code.rkt" "export-parts.rkt" "latex-words.rkt" "citations.rkt")
(provide org->latex)

;; character: name -> string or #f. file: what gives the files that this one includes.
(define (org->latex d character #:file [file (lambda (_name _from) "is not read here")])
  (define-values (j title not-there) (begin-export d character 'latex file))
  (define class (class-of j))
  (define body (append (contents j) (parts j class)))
  (define head (preamble j class title))
  (define all (append head (list "\\begin{document}" "") (if (and title (on? j "title")) (list "\\maketitle") '()) (apart body) (list "\\end{document}")))
  (exported (string-append (string-join all "\n") "\n") (and title (plain-title j title)) (left-out j not-there)))

;; ------------------------------------------------------------------------------------------------ what stands before the text

(define (class-of j) (let ([its (keyword-words (job-s j) "latex_class")]) (if (and its (regexp-match? #px"^[-A-Za-z0-9]+$" its)) its "article")))
(define (lines-said s key) (regexp-match* (pregexp (string-append "(?mi:^[ \t]*#\\+" key ":[ \t]*([^\r\n]*?)[ \t]*\r?$)")) s #:match-select second))
(define (preamble j class title)
  (define s (job-s j))
  (define (said key) (let ([w (keyword-words s key)]) (and w (not (string=? w "")) w)))
  (define compiler (string-downcase (or (said "latex_compiler") "pdflatex")))
  (define (field name words) (if words (list (string-append " " name "={" words "}")) '()))
  (define subtitle (said "subtitle"))
  (define author (and (on? j "author") (said "author")))
  (define email (and (asked? j "email") (said "email")))
  (define fields (append (field "pdfauthor" (and author (plain-title j author))) (field "pdftitle" (and title (plain-title j title))) (field "pdfkeywords" (and (said "keywords") (plain-title j (said "keywords"))))
                         (field "pdfsubject" (and (said "description") (plain-title j (said "description"))))))
  (define language (hash-ref languages (regexp-replace #px"[-_].*$" (string-downcase (or (said "language") "en")) "") "english"))
  (append
   (list (string-append "\\documentclass" (or (said "latex_class_options") "[11pt]") "{" class "}"))
   (if (member compiler '("xelatex" "lualatex")) '() '("\\usepackage[utf8]{inputenc}" "\\usepackage[T1]{fontenc}"))
   '("\\usepackage{graphicx}" "\\usepackage{longtable}" "\\usepackage{wrapfig}" "\\usepackage{rotating}" "\\usepackage[normalem]{ulem}" "\\usepackage{amsmath}" "\\usepackage{amssymb}" "\\usepackage{textcomp}" "\\usepackage{capt-of}")
   (if (regexp-match? #px":booktabs[ \t]+(?!nil)" s) '("\\usepackage{booktabs}") '())
   (if (regexp-match? #px":environment[ \t]+tabularx" s) '("\\usepackage{tabularx}") '())
   (if (regexp-match? #px"(?i:[.]svg\\])" s) '("\\usepackage{svg}") '())
   '("\\usepackage{hyperref}")
   (citation-packages j)
   (map (lambda (l) (regexp-replace #px"^(\\\\usepackage\\[[^]]*)AUTO([^]]*\\]\\{babel\\})" l (string-append "\\1" language "\\2"))) (append (lines-said s "latex_header") (lines-said s "latex_header_extra")))
   (if (or author email) (list (string-append "\\author{" (string-join (filter values (list (and author (words-of j author)) (and email (string-append "\\thanks{" (words-of j email) "}")))) "") "}")) '())
   (list (string-append "\\date{" (cond [(not (on? j "date")) ""] [(said "date") => (lambda (w) (words-of j w))] [else "\\today"]) "}")
         (string-append "\\title{" (if title (words-of j title) "") (if (and title subtitle) (string-append "\\\\\\medskip\n\\large " (words-of j subtitle)) "") "}"))
   (if (null? fields) '() (append (list "\\hypersetup{") (for/list ([f (in-list fields)] [i (in-naturals 1)]) (string-append f (if (= i (length fields)) "}" ",")))))))
(define (citation-packages j)
  (define c (job-sources j))
  (define look (sources-look c))
  (define used? (regexp-match? #px"\\[cite|(?i:#\\+print_bibliography:)" (job-s j)))
  (define (own? name) (regexp-match? (pregexp (string-append "\\\\usepackage(?:\\[[^]]*\\])?\\{" name "\\}")) (job-s j)))
  (define styles (cond [(not look) ""] [(regexp-match? #rx"=" look) (string-append "[" look "]")] [(regexp-match #px"^(.*)/(.*)$" look) => (lambda (m) (string-append "[bibstyle=" (second m) ",citestyle=" (third m) "]"))] [else (string-append "[style=" look "]")]))
  (case (and used? (sources-engine c))
    [(natbib) (if (own? "natbib") '() '("\\usepackage{natbib}"))]
    [(biblatex) (append (if (own? "biblatex") '() (list (string-append "\\usepackage" styles "{biblatex}"))) (for/list ([f (in-list (sources-files c))]) (string-append "\\addbibresource{" f "}")))]
    [else '()]))
(define languages
  (hash "en" "english" "de" "ngerman" "fr" "french" "es" "spanish" "it" "italian" "nl" "dutch" "pt" "portuguese" "sv" "swedish" "da" "danish" "nb" "norsk" "no" "norsk" "nn" "nynorsk" "fi" "finnish" "pl" "polish"
        "cs" "czech" "sk" "slovak" "hu" "magyar" "ro" "romanian" "ru" "russian" "uk" "ukrainian" "el" "greek" "tr" "turkish" "ca" "catalan" "eo" "esperanto" "et" "estonian" "is" "icelandic" "sl" "slovene" "hr" "croatian"))

(define (contents j)
  (define asked (option j "toc" "t"))
  (cond [(equal? asked "nil") '()] [else (list (append (if (regexp-match? #px"^[0-9]+$" asked) (list (string-append "\\setcounter{tocdepth}{" asked "}")) '()) (list "\\tableofcontents")))]))

;; ------------------------------------------------------------------------------------------------ headings

(define (parts j class)
  (define-values (first-ones all) (outline-of j))
  (define commands (if (member class '("book" "report")) '("part" "chapter" "section" "subsection" "subsubsection") '("section" "subsection" "subsubsection" "paragraph" "subparagraph")))
  (define asked (string->number (option j "H" "3")))
  (define deepest (min (length commands) (if (and asked (exact-nonnegative-integer? asked)) asked 3)))
  (append (blocks j first-ones) (under j all commands deepest)))
;; Headings that go deeper than the class has names for are the items of a list.
(define (under j all commands deepest)
  (cond
    [(null? all) '()]
    [(<= (part-depth (first all)) deepest)
     (define p (first all))
     (define h (part-heading p))
     (define-values (words plain?) (heading-words j h))
     (append (list (list (string-append "\\" (list-ref commands (sub1 (part-depth p))) (if (numbered? j h) "" "*") (if plain? "" (string-append "[" (plain-heading j h) "]")) "{" words "}") (string-append "\\label{" (heading-label j h) "}")))
             (blocks j (part-elements p)) (under j (part-parts p) commands deepest) (under j (rest all) commands deepest))]
    [else
     (define-values (items others) (splitf-at all (lambda (p) (> (part-depth p) deepest))))
     (define kind (if (numbered? j (part-heading (first items))) "enumerate" "itemize"))
     (define its
       (for/list ([p (in-list items)])
         (define-values (words _plain?) (heading-words j (part-heading p)))
         (apart (cons (list (string-append (item-start words) words) (string-append "\\label{" (heading-label j (part-heading p)) "}")) (append (blocks j (part-elements p)) (under j (part-parts p) commands deepest))))))
     (cons (around kind "" (append* its)) (under j others commands deepest))]))
(define (item-start words) (if (regexp-match? #px"^\\[" words) "\\item\\relax " "\\item "))

(define (own-property j h key)
  (for*/or ([c (in-list (node-children h))] #:unless (eq? (node-type c) 'headline) [p (in-list (cond [(eq? (node-type c) 'section) (append* (map (lambda (x) (if (eq? (node-type x) 'property-drawer) (node-children x) '())) (node-children c)))]
                                                                                                     [(eq? (node-type c) 'property-drawer) (node-children c)] [else '()]))])
    (and (eq? (node-type p) 'node-property) (string-ci=? (first (node-facts p)) key) (second (node-facts p)))))
(define (numbered? j h)
  (define asked (option j "num" "t"))
  (define unnumbered (own-property j h "UNNUMBERED"))
  (and (not (equal? asked "nil")) (or (not unnumbered) (member unnumbered '("" "nil"))) (or (not (regexp-match? #px"^[0-9]+$" asked)) (<= (first (node-facts h)) (string->number asked)))))
(define (heading-label j h) (string-append "sec:" (or (let ([own (own-property j h "CUSTOM_ID")]) (and own (label-of own))) (number->string (add1 (or (index-of (map node-begin (nodes-of (job-tree j) 'headline)) (node-begin h)) 0))))))
(define (label-of words) (and (regexp-match? #px"^[-A-Za-z0-9:.+/ ]+$" words) (string-replace words " " "-")))

;; -> its words, and whether they may stand in the table of contents as they are
(define (heading-words j h)
  (define-values (_level state priority tags _comment) (apply values (node-facts h)))
  (define title (heading-title j h))
  (values (string-append (if (and state (on? j "todo")) (string-append "{\\bfseries\\sffamily " (plain->latex state) "} ") "")
                         (if (and priority (asked? j "pri")) (format "\\framebox{\\#~a} " (if (> priority 64) (string (integer->char priority)) priority)) "")
                         title
                         (if (and (pair? tags) (on? j "tags")) (string-append "\\hfill{}\\textsc{" (string-join (map plain->latex tags) ":") "}") ""))
          (not (regexp-match? #px"\\\\footnote|\\\\label|\\\\includegraphics" title))))
(define (heading-title j h)
  (define-values (at to) (title-place j h))
  (string-replace (if at (inlines j at to (title-parts h)) "") "\n" " "))
(define (plain-heading j h) (define-values (at to) (title-place j h)) (if at (plain-title j (substring (job-s j) at to)) ""))
;; Without marks, links and footnotes: for the fields of a PDF file and the table of contents
(define (plain-title j text)
  (plain->latex (regexp-replace* #px"(?<!\\p{L}|\\p{N})([*/_=~+])(\\S(?:[^\n]*?\\S)?)\\1(?!\\p{L}|\\p{N})" (regexp-replace* #px"\\[\\[[^]]*\\](?:\\[([^]]*)\\])?\\]|\\[(?:fn|cite)[^]:]*:[^]]*\\]" text "\\1") "\\2")))

;; ------------------------------------------------------------------------------------------------ blocks

;; A block is a list of lines; an empty line stands between two of them.
(define (apart blocks) (if (null? blocks) '() (append (first blocks) (append* (for/list ([b (in-list (rest blocks))]) (cons "" b))))))
(define (around name options lines) (append (list (string-append "\\begin{" name "}" options)) lines (list (string-append "\\end{" name "}"))))

(define (blocks j nodes [deep 0])      ; deep: how many numbered lists it is in
  (define hidden (hidden-results j nodes))
  (filter pair? (append* (for/list ([n (in-list nodes)] #:unless (memq n hidden)) (block j n deep)))))

(define (block j n deep)               ; -> list of blocks
  (define s (job-s j))
  (define kids (node-children n))
  (define (within) (apart (blocks j kids deep)))
  (define (own-lines) (element-lines s n))
  (define (time-line) (list (list (string-append "\\noindent " (plain->latex (string-trim (substring s (node-begin n) (node-end n))))))))
  (case (node-type n)
    [(paragraph) (if (or (on? j "<") (not (only-dates? s n))) (paragraph j n) '())]
    [(plain-list) (list (list-lines j n deep))]
    [(quote-block) (list (around "quote" "" (within)))]
    [(center-block) (list (around "center" "" (within)))]
    [(special-block)
     (define name (let ([m (regexp-match #px"(?mi:^[ \t]*#\\+begin_(\\S+))" (substring s (node-begin n) (node-end n)))]) (if m (second m) "")))
     (define options (attribute (attributes-of s n) ":options"))
     (if (regexp-match? #px"^[A-Za-z]+[*]?$" name) (list (around name (or options "") (with-label s n "" (within)))) (blocks j kids deep))]
    [(dynamic-block) (blocks j kids deep)]
    [(drawer) (if (drawer-shown? j n) (blocks j kids deep) '())]
    [(src-block) (if (member (exports-of j n) '("results" "none")) '() (list (append (verbatim ((job-code j) n)) (let ([c (caption j n "lst" "figure")]) (if c (list c) '())))))]
    [(example-block) (list (verbatim (block-lines s n)))]
    [(fixed-width) (if (on? j ":") (list (verbatim (fixed-lines s n))) '())]
    [(verse-block) (list (around "verse" "" (verse j n)))]
    [(table) (if (on? j "|") (if (equal? (node-facts n) '(org)) (table j n) (list (verbatim (own-lines)))) '())]
    [(horizontal-rule) (list (list "\\noindent\\rule{\\textwidth}{0.5pt}"))]
    [(latex-environment) (if (on? j "tex") (list (let ([l (own-lines)]) (if (regexp-match? #px"\\\\label\\{" (string-join l "\n")) l (cons (first l) (with-label s n "eq" (rest l)))))) (list (verbatim (own-lines))))]
    [(export-block) (if (string=? (export-kind s n) "latex") (list (filter (lambda (l) (not (string=? l ""))) (block-lines s n))) '())]
    [(keyword)
     (define-values (key words) (apply values (node-facts n)))
     (case (string-downcase key)
       [("latex") (list (list words))]
       [("toc") (cond [(regexp-match #px"^headlines(?:[ \t]+([0-9]+))?" words) => (lambda (m) (list (append (if (second m) (list (string-append "\\setcounter{tocdepth}{" (second m) "}")) '()) (list "\\tableofcontents"))))]
                      [(string=? words "tables") (list (list "\\listoftables"))] [(string=? words "listings") (list (list "\\listoffigures"))] [else '()])]
       [("print_bibliography") (bibliography j words)]
       [else '()])]
    [(planning) (if (asked? j "p") (time-line) '())]
    [(clock) (if (asked? j "c") (time-line) '())]
    [(property-drawer) (if (asked? j "prop") (list (verbatim (for/list ([p (in-list kids)]) (string-append (first (node-facts p)) ": " (second (node-facts p)))))) '())]
    [else '()]))

;; A line that would end it gets a space. In a note at the foot of the page LaTeX takes no such block (footnote-words).
(define (verbatim lines) (around "verbatim" "" (map (lambda (l) (string-replace l "\\end{verbatim}" "\\end {verbatim}")) lines)))

;; What `#+NAME:` says above an element, and the label for links to it: a table's begins with "tab:".
(define (name-of s n)
  (define m (regexp-match #px"^(?:[ \t]*#\\+[A-Za-z_]+(?:\\[[^\r\n]*\\])?:[^\r\n]*\r?\n)*?[ \t]*#\\+(?i:name):[ \t]*([^\r\n]*?)[ \t]*\r?\n" (substring s (node-begin n) (node-end n))))
  (and m (not (string=? "" (second m))) (second m)))
(define (named-label kind name) (string-append kind (if (string=? kind "") "" ":") (or (label-of name) (string-append* (for/list ([b (in-bytes (string->bytes/utf-8 name))]) (number->string b))))))
(define (with-label s n kind lines) (let ([name (name-of s n)]) (if name (cons (string-append "\\label{" (named-label kind name) "}") lines) lines)))
;; `\caption` with its label, or with a kind `\captionof` for what does not float; or #f
(define (caption j n kind [outside #f])
  (define words (caption-of (job-s j) n))
  (define name (name-of (job-s j) n))
  (define short (let ([m (regexp-match #px"(?mi:^[ \t]*#\\+caption\\[([^\r\n]*?)\\]:)" (substring (job-s j) (node-begin n) (node-end n)))]) (and m (second m))))
  (define label (if name (string-append "\\label{" (named-label kind name) "}") ""))
  (cond [(and words (not (string=? words "")))
         (string-append (if outside (string-append "\\captionof{" outside "}") "\\caption") (cond [short (string-append "[" (plain-title j short) "]")] [(regexp-match? #px"\\[fn:" words) (string-append "[" (plain-title j words) "]")] [else ""])
                        "{" label (words-of j words #:marks? #t) "}")]
        [name label]
        [else #f]))
(define (captioned? j n) (let ([w (caption-of (job-s j) n)]) (and w (not (string=? w "")))))

;; What `#+ATTR_LATEX:` says above an element -> list of (name words)
(define (attributes-of s n)
  (define head (regexp-match #px"^(?:[ \t]*#\\+[A-Za-z_]+(?:\\[[^\r\n]*\\])?:[^\r\n]*\r?\n)+" (substring s (node-begin n) (node-end n))))
  (define all (if head (string-join (regexp-match* #px"(?mi:^[ \t]*#\\+attr_latex:[ \t]*([^\r\n]*))" (car head) #:match-select second) " ") ""))
  (regexp-match* #px"(?:^|[ \t])(:[-A-Za-z]+)((?:[ \t]+(?!:[A-Za-z])[^ \t]+)*)" all #:match-select rest))
(define (attribute all name) (for/first ([a (in-list all)] #:when (string-ci=? (first a) name)) (let ([w (string-trim (second a))]) (if (regexp-match? #px"^\".*\"$" w) (substring w 1 (sub1 (string-length w))) w))))

(define (paragraph j n)
  (define picture (only-picture j n latex-pictures))
  (cond
    [picture (picture-block j n picture)]
    [else
     (define words (inlines j (node-inside n) (node-inside-end n) (node-children n)))
     (define lines (map (lambda (l) (string-trim l #px"[ \t]+")) (string-split words "\n")))
     (define full (filter (lambda (l) (not (string=? l ""))) lines))      ; an empty line would end the paragraph
     (if (null? full) '() (list full))]))
(define (picture-block j n file)
  (define all (attributes-of (job-s j) n))
  (define float (attribute all ":float"))
  (define line (picture file all))
  (define words (caption j n "fig"))
  (define place (or (attribute all ":placement") (if (equal? float "wrap") "{l}{0.5\\textwidth}" "[htbp]")))
  (cond [(equal? float "nil") (list (around "center" "" (append (list line) (let ([c (caption j n "fig" "figure")]) (if c (list c) '())))))]
        [(or float (captioned? j n) (name-of (job-s j) n))
         (list (around (case float [("wrap") "wrapfigure"] [("sideways") "sidewaysfigure"] [("multicolumn") "figure*"] [else "figure"]) (if (equal? float "sideways") "" place) (append (list "\\centering" line) (if words (list words) '()))))]
        [else (list (around "center" "" (list line)))]))
(define (picture file all)
  (define sizes (filter values (list (let ([w (attribute all ":width")]) (cond [w (string-append "width=" w)] [(or (attribute all ":height") (attribute all ":scale")) #f] [else "width=.9\\linewidth"]))
                                     (let ([h (attribute all ":height")]) (and h (string-append "height=" h))) (let ([x (attribute all ":scale")]) (and x (string-append "scale=" x))) (attribute all ":options"))))
  (define svg? (regexp-match? #px"(?i:[.]svg)$" file))
  (string-append (if svg? "\\includesvg[" "\\includegraphics[") (string-join sizes ",") "]{" (if svg? (regexp-replace #px"[.][^.]*$" file "") file) "}"))

(define (verse j n)
  (define words (inlines j (node-inside n) (node-inside-end n) (node-children n) #:lines? #t))
  (define lines (string-split (string-trim words "\n") "\n" #:trim? #f))
  (define least (apply min 99 (for/list ([l (in-list lines)] #:unless (string=? "" (string-trim l))) (string-length (car (regexp-match #px"^[ \t]*" l))))))
  (for/list ([l (in-list lines)])
    (define m (regexp-match #px"^([ \t]*)(.*?)(?:\\\\\\\\\\[0pt\\])?$" l))
    (define room (max 0 (- (string-length (second m)) least)))
    (if (string=? (third m) "") "\\vspace*{1em}" (string-append (if (zero? room) "" (format "\\hspace*{~aem}" room)) (third m) "\\\\[0pt]"))))

;; ---- lists

(define (list-lines j n deep)
  (define s (job-s j))
  (define items (node-children n))
  (define ordered? (equal? (node-facts n) '(ordered)))
  (define kind (cond [ordered? "enumerate"] [(and (pair? items) (item-tag s (first items))) "description"] [else "itemize"]))
  (define its
    (for/list ([i (in-list items)])
      (define start (and ordered? (third (node-facts i))))
      (append (if (and start (< deep 4)) (list (format "\\setcounter{enum~a}{~a}" (list-ref '("i" "ii" "iii" "iv") deep) (sub1 start))) '())
              (item-lines j i (if ordered? (add1 deep) deep)))))
  (around kind "" (append* its)))
(define (item-lines j i deep)
  (define s (job-s j))
  (define-values (tags elements) (splitf-at (node-children i) (lambda (k) (< (node-begin k) (or (node-inside i) (node-end i))))))
  (define tag (item-tag s i))
  (define box-words (case (second (node-facts i)) [(on) "$\\boxtimes$"] [(off) "$\\square$"] [(trans) "$\\boxminus$"] [else #f]))
  (define about (and tag (string-replace (inlines j (car tag) (cdr tag) tags #:marks? #t) "\n" " ")))
  (define mark (cond [(and box-words about) (string-append "\\item[{" box-words " " about "}] ")] [(or box-words about) => (lambda (w) (string-append "\\item[{" w "}] "))] [else #f]))
  (define its (blocks j elements deep))
  (define words? (and (pair? elements) (eq? (node-type (first elements)) 'paragraph) (pair? its) (not (regexp-match? #px"^\\\\begin" (first (first its))))))
  (define lines
    (cond [words? (define l (apart its)) (cons (string-append (or mark (item-start (first l))) (first l)) (rest l))]
          [else (cons (string-trim (or mark "\\item") #:left? #f) (apart its))]))
  (define notes (and tag (notes-below j)))
  (if (pair? (or notes '())) (append lines notes) lines))

;; ---- tables

(define (table j n)
  (define s (job-s j))
  (define all (attributes-of s n))
  (define-values (rows sides groups) (table-shape j n))
  (define wide (length sides))
  (define environment (or (attribute all ":environment") "tabular"))
  (define (yes? name) (let ([w (attribute all name)]) (and w (not (equal? w "nil")))))
  (define nice? (yes? ":booktabs"))
  (define (cell c) (if (node-inside c) (string-trim (string-replace (inlines j (node-inside c) (node-inside-end c) (node-children c) #:cell? #t #:marks? #t) "\n" " ")) ""))
  (define align
    (or (attribute all ":align")
        (string-append* (for/list ([x (in-list sides)] [g (in-list groups)] [i (in-naturals)])
                          (string-append (if (and (car g) (not (and (> i 0) (cdr (list-ref groups (sub1 i)))))) "|" "") x (if (cdr g) "|" ""))))))
  (define full (dropf (reverse (dropf (reverse rows) (lambda (r) (and nice? (eq? r 'rule))))) (lambda (r) (and nice? (eq? r 'rule)))))
  (define lines
    (for/list ([r (in-list full)])
      (if (eq? r 'rule) (if nice? "\\midrule" "\\hline")
          (string-append (string-join (append (map cell r) (make-list (- wide (length r)) "")) " & ") "\\\\[0pt]"))))
  (define inside (if nice? (append (list "\\toprule") lines (list "\\bottomrule")) lines))
  (define width (attribute all ":width"))
  (define long? (string=? environment "longtable"))
  (define (own before) (around environment (string-append (if (and width (not long?)) (string-append "{" width "}") "") "{" align "}") (append before inside)))
  (define float (attribute all ":float"))
  (define floats? (and (not (equal? float "nil")) (or float (captioned? j n) (name-of s n))))
  (cond
    [(or (zero? wide) (null? full)) '()]
    [else
     (define words (caption j n "tab" (and (not floats?) (not long?) "table")))
     (define its
       (cond [long? (own (if words (list (string-append words "\\\\[0pt]")) '()))]
             [floats? (around (case float [("sideways" "sidewaystable") "sidewaystable"] [("multicolumn") "table*"] [("wrap") "wraptable"] [else "table"])
                              (or (attribute all ":placement") (case float [("sideways" "sidewaystable") ""] [("wrap") "{l}{0.5\\textwidth}"] [else "[htbp]"]))
                              (append (if words (list words) '()) (list "\\centering") (own '())))]
             [(equal? (attribute all ":center") "nil") (append (if words (list words) '()) (own '()))]
             [else (around "center" "" (append (if words (list words) '()) (own '())))]))
     (list (append its (notes-below j)))]))

;; ---- footnotes

;; Where LaTeX takes no note, as in a table, only its mark stands, and the note follows what it is in. waiting: a list of the numbers and nodes of such, in job-notes under the name 'waiting.
(define (waiting j) (let ([its (assq 'waiting (unbox (job-notes j)))]) (if its (cdr its) '())))
(define (set-waiting! j its) (set-box! (job-notes j) (cons (cons 'waiting its) (filter (lambda (x) (not (eq? (car x) 'waiting))) (unbox (job-notes j))))))
(define (notes-below j)
  (define its (reverse (waiting j)))
  (set-waiting! j '())
  (for/list ([w (in-list its)]) (string-append "\\footnotetext[" (number->string (first w)) "]{" (footnote-words j (second w) (third w)) "}")))
(define (footnote j n marks?)
  (define label (first (node-facts n)))
  (define key (or label n))
  (define met (filter (lambda (x) (not (eq? (car x) 'waiting))) (unbox (job-notes j))))
  (cond [(assoc key met) => (lambda (x) (string-append "\\textsuperscript{\\ref{fn:" (number->string (cdr x)) "}}"))]
        [else
         (define number (add1 (length met)))
         (set-box! (job-notes j) (cons (cons key number) (unbox (job-notes j))))
         (cond [marks? (set-waiting! j (cons (list number label n) (waiting j))) "\\footnotemark{}"]
               [else (string-append "\\footnote{" (footnote-words j label n) "}")])]))
(define (footnote-words j label n)
  (define all (nodes-of (job-tree j) 'footnote-reference))
  (define of-label (if label (filter (lambda (x) (equal? label (first (node-facts x)))) all) (list n)))
  (define written (findf node-inside of-label))
  (define definition (and label (findf (lambda (d) (equal? label (first (node-facts d)))) (nodes-of (job-tree j) 'footnote-definition))))
  (define lines
    (cond [written (list (string-trim (inlines j (node-inside written) (node-inside-end written) (node-children written))))]
          [definition (without-verbatim (apart (blocks j (node-children definition))))]
          [else '()]))
  (define number (cdr (assoc (or label n) (unbox (job-notes j)))))
  (string-append (string-join (map (lambda (l) (if (string=? l "") "\\par" l)) lines) "\n") (if (> (length of-label) 1) (format "\\label{fn:~a}" number) "")))
(define (without-verbatim lines)
  (define-values (its _in?)
    (for/fold ([its '()] [in? #f]) ([l (in-list lines)])
      (cond [(string=? l "\\begin{verbatim}") (values its #t)] [(string=? l "\\end{verbatim}") (values its #f)]
            [in? (values (cons (string-append "\\texttt{" (plain->latex l) "}\\\\[0pt]") its) #t)] [else (values (cons l its) #f)])))
  (reverse its))

;; ------------------------------------------------------------------------------------------------ words

;; What stands from `from` to `to`, where `kids` are the objects in it. marks?: only the marks of footnotes may stand here.
(define (inlines j from to kids #:cell? [cell? #f] #:lines? [lines? #f] #:marks? [marks? #f] #:linked? [linked? #f])
  (define s (job-s j))
  (define (plain a b) (words j a b))
  (define-values (parts at)
    (for/fold ([parts '()] [at (or from 0)]) ([n (in-list kids)] #:when (and from (>= (node-begin n) at) (<= (node-end n) to)))
      (define end (- (node-end n) (node-blank n)))
      (define its (object j n end cell? marks? linked?))
      (values (list* (if (string=? its "") "" (substring s end (node-end n))) its (plain at (node-begin n)) parts) (node-end n))))
  (define all (string-append* (reverse (if from (cons (plain at to) parts) parts))))
  (define noted (notes-placed all))
  (if lines? noted (regexp-replace* #px"[ \t]*\r?\n[ \t]*" noted "\n")))

(define (words j from to)
  (define s (job-s j))
  (define quoted (if (asked? j "'") (with-quotes s from to) (substring s from to)))
  (define its (plain->latex (string-replace quoted "\r\n" "\n") #:dots? (on? j "-")))
  (if (asked? j "\\n") (string-replace its "\n" "\\\\[0pt]\n") its))
;; `':t`: straight quotes as they are printed in English. One opens where a word begins after it and none ends before it.
(define (with-quotes s from to)
  (define (at i) (if (and (>= i 0) (< i (string-length s))) (string-ref s i) #\space))
  (list->string
   (for/list ([i (in-range from to)])
     (define c (string-ref s i))
     (define before (at (sub1 i)))
     (define opens? (and (not (char-whitespace? (at (add1 i)))) (or (char-whitespace? before) (memv before '(#\( #\[ #\{ #\- #\u2013 #\u2014 #\" #\')) (and (memv before '(#\* #\/ #\_ #\+)) (or (char-alphabetic? (at (add1 i))) (char-numeric? (at (add1 i))))))))
     (case c [(#\") (if opens? #\u201C #\u201D)] [(#\') (if opens? #\u2018 #\u2019)] [else c]))))

(define (words-of j text #:marks? [marks? #f])
  (define d (read-document (string-append text "\n") (org-text-settings (job-d j))))
  (define p (findf (lambda (n) (eq? (node-type n) 'paragraph)) (append* (map node-children (node-children (org-text-tree d))))))
  (if p (string-trim (string-replace (inlines (with-text j (org-text-text d) d) (node-inside p) (node-inside-end p) (node-children p) #:marks? marks?) "\n" " ")) (plain->latex text)))

(define (object j n end cell? marks? linked?)
  (define s (job-s j))
  (define raw (substring s (node-begin n) end))
  (define (within) (if (node-inside n) (inlines j (node-inside n) (node-inside-end n) (node-children n) #:cell? cell? #:marks? marks? #:linked? linked?) ""))
  (define (plainly) (words j (node-begin n) end))
  (define (marked command) (if (on? j "*") (string-append "\\" command "{" (within) "}") (string-append (words j (node-begin n) (node-inside n)) (within) (words j (node-inside-end n) end))))
  (define (drawn command)              ; no note may stand in what has a line drawn at it
    (cond [(on? j "*") (define its (inlines j (node-inside n) (node-inside-end n) (node-children n) #:cell? cell? #:marks? #t #:linked? linked?))
                       (string-append "\\" command "{" its "}" (if marks? "" (string-append* (notes-below j))))]
          [else (marked command)]))
  (define (code text) (string-append "\\texttt{" (plain->latex (regexp-replace* #px"\\s*\r?\n\\s*" text " ")) "}"))
  (case (node-type n)
    [(bold) (marked "textbf")] [(italic) (marked "emph")] [(underline) (drawn "uline")] [(strike-through) (drawn "sout")]
    [(verbatim code) (code (substring raw 1 (sub1 (string-length raw))))]
    [(subscript superscript)
     (define braces? (regexp-match? #px"^.\\{" raw))
     (if (or (not (on? j "^")) (and (equal? (option j "^" "t") "{}") (not braces?)))
         (if (node-inside n) (string-append (words j (node-begin n) (node-inside n)) (within) (words j (node-inside-end n) end)) (plainly))
         (string-append (if (eq? (node-type n) 'subscript) "\\textsubscript{" "\\textsuperscript{") (if (node-inside n) (within) (plain->latex (regexp-replace* #px"^[{]|[}]$" (substring raw 1) ""))) "}"))]
    [(line-break) (if cell? " " "\\\\[0pt]\n")]
    [(link) (link-words j n raw linked? marks?)]
    [(footnote-reference) (if (on? j "f") (footnote j n marks?) "")]
    [(entity latex-fragment) (formula j raw plainly)]
    [(timestamp) (string-append "\\textit{" (plain->latex raw) "}")]
    [(statistics-cookie) (if (on? j "stat") (plainly) "")]
    [(target) (string-append "\\label{at:" (number->string (node-begin n)) "}")]
    [(radio-target) (string-append "\\label{at:" (number->string (node-begin n)) "}" (within))]
    [(export-snippet) (if (string-ci=? (first (node-facts n)) "latex") (regexp-replace #px"@@$" (regexp-replace #px"^@@[^:]+:" raw "") "") "")]
    [(inline-src-block inline-babel-call) (let ([its (inline-code j raw end)]) (if its (code its) ""))]
    [(citation) (citation j n marks?)]
    [else (plainly)]))

(define (formula j raw plainly)
  (define m (regexp-match #px"^\\\\([A-Za-z]+[0-9]*)(\\{\\})?$" raw))
  (define dollars (regexp-match #px"^\\$([^$].*)\\$$" (string-replace raw "\n" " ")))
  (define its (and m (on? j "e") (named->latex (second m) ((job-character j) (second m)))))
  (cond [its its]
        [(regexp-match #px"^\\\\_( +)$" raw) => (lambda (m) (format "\\hspace*{~aem}" (/ (string-length (second m)) 2.0)))]
        [(not (on? j "tex")) (plainly)]
        [dollars (string-append "\\(" (second dollars) "\\)")]
        [else raw]))

;; ---- citations

(define (citation j n marks?)
  (define c (job-sources j))
  (define its (read-citation (job-s j) n))
  (define way (if (string=? (cited-name its) "") (sources-way c) (cited-name its)))
  (cond [(not (eq? (sources-engine c) 'text)) (citation-command j c its n)]
        [(and (equal? way "note") (not marks?) (not (in-note? j n))) (as-note (string-append "\\footnote{" (ended (pieces-words j (citation-pieces c its) n)) "}"))]
        [else (pieces-words j (citation-pieces c its) n)]))
(define (range-words j place n) (string-replace (inlines j (car place) (cdr place) (node-children n) #:marks? #t) "\n" " "))
(define (pieces-words j pieces [n #f])
  (string-append*
   (for/list ([p (in-list (joined-pieces (job-s j) pieces))])
     (cond [(string? p) (plain->latex p)]
           [else (case (first p) [(emphasis) (string-append "\\emph{" (plain->latex (second p)) "}")] [(address) (string-append "\\url{" (address->latex (second p)) "}")] [else (range-words j (cons (second p) (third p)) (or (fourth p) n))])]))))

;; As the package has it. A command that takes several sources has only one place for words before them and one after, but for those of biblatex that end in "s"; else each gets its own.
(define (citation-command j c its n)
  (define references (cited-references its))
  (define keys (string-join (map reference-key references) ","))
  (define-values (bare? caps? full?) (values (cited-bare? its) (cited-caps? its) (cited-full? its)))
  (define biblatex? (eq? (sources-engine c) 'biblatex))
  (define base
    (case (cited-name its)
      [("author") (if (eq? biblatex? full?) "citeauthor" "citeauthor*")]
      [("noauthor") (if biblatex? (if bare? "cite*" "autocite*") (if bare? "citeyear" "citeyearpar"))]
      [("text") (if biblatex? "textcite" (string-append (if bare? "citealt" "citet") (if full? "*" "")))]
      [("locators") (cond [biblatex? (if bare? "notecite" "pnotecite")] [else (string-append (if bare? "citealp" "citep") (if full? "*" ""))])]
      [else (if biblatex? (if bare? "cite" "autocite") (string-append (if bare? "citealp" "citep") (if full? "*" "")))]))
  (define (words place node) (and place (range-words j place (or node n))))
  (define (both a b between) (cond [(and a b) (string-append a between b)] [else (or a b)]))
  (define (argument w) (string-append "[" (if (and w (regexp-match? #px"[][]" w)) (string-append "{" w "}") (or w "")) "]"))
  (define (arguments before after) (string-append (if before (argument before) "") (if (or before after) (argument after) "")))
  (define (command name) (string-append "\\" (if caps? (string-append (string-upcase (substring name 0 1)) (substring name 1)) name)))
  (define-values (first-words last-words) (values (words (cited-prefix its) #f) (words (cited-suffix its) #f)))
  (define (before r) (words (reference-prefix r) (reference-node r)))
  (define (after r) (words (reference-suffix r) (reference-node r)))
  (define (one name r before after) (string-append name (arguments before after) "{" (reference-key r) "}"))
  (define own-words? (ormap (lambda (r) (or (reference-prefix r) (reference-suffix r))) references))
  (cond
    [(string=? (cited-name its) "nocite") (string-append "\\nocite{" keys "}")]
    [(eq? (sources-engine c) 'bibtex)
     (define (cite keys before after) (string-append (if before (string-append before " ") "") "\\cite" (arguments #f after) "{" keys "}"))
     (if own-words?
         (string-join (for/list ([r (in-list references)] [i (in-naturals 1)]) (cite (reference-key r) (if (= i 1) (both first-words (before r) " ") (before r)) (if (= i (length references)) (both (after r) last-words ", ") (after r)))) "; ")
         (cite keys first-words last-words))]
    [(null? (rest references)) (define r (first references)) (one (command base) r (both first-words (before r) " ") (both (after r) last-words ", "))]
    [(not own-words?) (string-append (command base) (arguments first-words last-words) "{" keys "}")]
    [(and biblatex? (member base '("autocite" "cite" "textcite")))
     (define (round w) (string-append "(" (or w "") ")"))
     (string-append (command base) "s" (if (or first-words last-words) (string-append (round first-words) (round last-words)) "") (string-append* (for/list ([r (in-list references)]) (string-append (argument (before r)) (argument (after r)) "{" (reference-key r) "}"))))]
    [else
     (define citep? (regexp-match? #px"^citep" base))
     (define name (command (if citep? (string-replace base "citep" "citealp") base)))
     (define end (sub1 (length references)))
     (define all (string-join (for/list ([r (in-list references)] [i (in-naturals)]) (one name r (if (= i 0) (both first-words (before r) " ") (before r)) (if (= i end) (both (after r) last-words ", ") (after r)))) "; "))
     (if citep? (string-append "\\citetext{" all "}") all)]))

(define (bibliography j words)
  (define c (job-sources j))
  (define style (or (sources-look c) (if (eq? (sources-engine c) 'natbib) "plainnat" "plain")))
  (define files (string-join (map (lambda (f) (regexp-replace #px"(?i:[.]bib)$" f "")) (sources-files c)) ","))
  (case (sources-engine c)
    [(natbib bibtex) (list (list (string-append "\\bibliographystyle{" style "}") (string-append "\\bibliography{" files "}")))]
    [(biblatex)
     (define options (for*/list ([o (in-list (regexp-match* #px":([-a-z]+)[ \t]+(\"[^\"]*\"|\\S+)" words #:match-select rest))] [w (in-list (if (member (first o) '("keyword" "notkeyword")) (string-split (second o) ",") (list (string-trim (second o) "\""))))]) (string-append (first o) "=" w)))
     (list (list (string-append "\\printbibliography" (if (null? options) "" (string-append "[" (string-join options ",") "]")))))]
    [else (for/list ([p (in-list (list-pieces c))]) (list (string-append "\\noindent " (pieces-words j p))))]))

;; ---- links

(define latex-pictures #px"(?i:[.](?:png|jpe?g|svg|pdf|eps))$")

(define (link-words j n raw linked? marks?)
  (define s (job-s j))
  (define address (link-address j n))
  (define its-words (and (node-inside n) (inlines j (node-inside n) (node-inside-end n) (node-children n) #:marks? marks? #:linked? #t)))
  (define only-words (and its-words (null? (node-children n)) (substring s (node-inside n) (node-inside-end n))))
  (define file (or (regexp-match #px"^(?i:file(?:[+](?:sys|emacs))?):(.*?)(?:::(.*))?$" address) (regexp-match #px"^((?:[.]{0,2}|~)/.*?)(?:::(.*))?$" address)))
  (define path (and file (second file)))
  (define (to where) (cond [linked? (or its-words (plain->latex where))] [its-words (string-append "\\href{" (address->latex where) "}{" its-words "}")] [else (string-append "\\url{" (address->latex where) "}")]))
  (cond
    [(memq 'radio (node-facts n)) (define t (radio-place j (or only-words raw))) (if t (to-label (string-append "at:" (number->string t)) (or its-words (plain->latex raw))) (or its-words (plain->latex raw)))]
    [(and (not its-words) (picture-file address latex-pictures)) => (lambda (p) (picture p '()))]
    [(and only-words (picture-file only-words latex-pictures)) => (lambda (p) (string-append "\\href{" (address->latex (or path address)) "}{" (picture p '()) "}"))]
    [(and path (not (string=? path ""))) (to path)]
    [(regexp-match? #px"^(?i:https?|ftp|mailto|doi|news|irc):" address) (to (regexp-replace #px"^(?i:doi:)" address "https://doi.org/"))]
    [(regexp-match? #px"^(?i:help|shell|elisp|info|gnus|shortdoc|w3m|bbdb|bibtex|docview|mhe|rmail|eww):" address) (or its-words (plain->latex address))]
    [else (here-words j address its-words)]))
(define (to-label label words) (string-append "\\hyperref[" label "]{" words "}"))
(define (radio-place j words)
  (for/first ([t (in-list (nodes-of (job-tree j) 'radio-target))] #:when (string-ci=? (string-join (string-split (substring (job-s j) (node-inside t) (node-inside-end t)))) (string-join (string-split words)))) (node-begin t)))
;; To a place in this file: with words a link on them, otherwise the number that it has.
(define (here-words j address its-words)
  (define s (job-s j))
  (define tree (job-tree j))
  (define at (place-of (job-d j) s tree address))
  (define (goes-along? h) (let-values ([(_first all) (outline-of j)]) (let look ([all all]) (ormap (lambda (p) (or (= (node-begin (part-heading p)) (node-begin h)) (look (part-parts p)))) all))))
  (define (shown label [number? #t]) (if its-words (to-label label its-words) (if number? (string-append "\\ref{" label "}") #f)))
  (define plain (or its-words (plain->latex (regexp-replace #px"^(?:#|[*]+)" address ""))))
  (define h (and (number? at) (findf (lambda (h) (= (node-begin h) at)) (nodes-of tree 'headline))))
  (define element (and (number? at) (not h) (findf (lambda (n) (and (<= (node-begin n) at) (< at (node-end n)))) (append* (for/list ([type (in-list '(table paragraph src-block latex-environment special-block))]) (nodes-of tree type))))))
  (define target (and (number? at) (findf (lambda (t) (= (node-begin t) at)) (nodes-of tree 'target))))
  (cond
    [h (cond [(not (goes-along? h)) plain] [(or its-words (numbered? j h)) (shown (heading-label j h))] [else (to-label (heading-label j h) (plain-heading j h))])]
    [target (shown (string-append "at:" (number->string at)))]
    [(and element (name-of s element))
     => (lambda (name)
          (define kind (case (node-type element) [(table) "tab"] [(paragraph) (and (only-picture j element latex-pictures) "fig")] [(src-block) (and (captioned? j element) "lst")] [(latex-environment) "eq"] [else ""]))
          (if kind (shown (named-label kind name)) plain))]
    [else plain]))
