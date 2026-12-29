#lang rackmac/part
;; An Org file as Markdown, for somebody without Org, and from that as a Word file or a web page (exports.rkt). What goes along and what stays out is as in Emacs's own export, by
;; `#+OPTIONS:`, the tags `noexport` and `export`, and `:exports` of a block. Nothing is run. The files that `#+INCLUDE:` names it is given (include.rkt). It knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt" "edits.rkt" "links.rkt" "code.rkt" "include.rkt")
(provide (struct-out exported) org->markdown)

;; text: the Markdown. title: what `#+TITLE:` says, or #f. pictures: the files that are shown. missing: what could not go along, each a few words such as "2 results of code that is not run here".
(struct exported (text title missing) #:transparent)

;; What the writing of one file goes by. for: 'markdown, or 'pages for what becomes a Word file or a web page, where a reader never sees the marks. options: of `#+OPTIONS:`, name -> words.
;; deeper: how much deeper headings are than in Org. notes: a box of the labels of the footnotes met so far, the latest first. left: a box of what is left out. header: what the header of a block of code says.
;; code: the lines of a block, with those of other blocks that it takes into it.
(struct job (s d tree for options character deeper notes left header code))
(define (with-text j s d) (job s d (org-text-tree d) (job-for j) (job-options j) (job-character j) (job-deeper j) (job-notes j) (job-left j) (job-header j) (job-code j)))
(define (option j name usual) (hash-ref (job-options j) name usual))
(define (on? j name) (not (equal? (option j name "t") "nil")))
(define (asked? j name) (not (equal? (option j name "nil") "nil")))

;; character: name -> string or #f. for: 'markdown or 'pages. file: what gives the files that this one includes (include.rkt).
(define (org->markdown d0 character #:for [for 'markdown] #:file [file (lambda (_name _from) "is not read here")])
  (define-values (with-files not-there) (with-includes d0 file))
  (define d (if (string? with-files) (read-as d0 with-files) d0))
  (define filled (with-macros d))
  (define s (org-text-text filled))
  (define title (let ([t (keyword-words s "title")]) (and t (not (string=? t "")) t)))
  (define options (options-of s))
  (define titled? (and title (not (equal? (hash-ref options "title" "t") "nil"))))
  (define tree (org-text-tree filled))
  (define out? (left-out-headings s filled tree options))
  ;; The highest heading that goes along counts as the first level
  (define highest (apply min 99 (for/list ([h (in-list (headings tree))] #:unless (out? h #f)) (first (node-facts h)))))
  (define header (headers-of s tree))
  (define references (references-of s (nodes-of tree 'src-block) header))
  (define (code n) (let-values ([(lines _unknown) (references (block-lines s n) n 'export)]) lines))
  (define j (job s filled tree for options character (- (if titled? 2 1) highest) (box '()) (box '()) header code))
  (define (shown key usual) (and (not (equal? (hash-ref options key usual) "nil")) (keyword-words s key)))
  (define about (filter (lambda (w) (and w (not (string=? w "")))) (list (shown "author" "t") (shown "email" "nil") (shown "date" "t"))))
  (define subtitle (keyword-words s "subtitle"))
  (define top
    (append (if titled? (list (list (string-append "# " (words-of j title)))) '())
            (if (and titled? subtitle (not (string=? subtitle ""))) (list (list (string-append "**" (words-of j subtitle) "**"))) '())
            (if (pair? about) (list (list (string-join (for/list ([w (in-list about)]) (words-of j w)) ", "))) '())))
  (define body (sections j out?))
  (define notes (footnotes j))
  (define all (apart (append top body notes)))
  (exported (string-append (string-join all "\n") (if (null? all) "" "\n")) (and title (plain-words j title)) (append (remove-duplicates not-there) (counted (reverse (unbox (job-left j)))))))

(define (counted all)
  (for/list ([w (in-list (remove-duplicates all))])
    (define n (count (lambda (x) (equal? x w)) all))
    (if (= n 1) (string-append (if (regexp-match? #px"^[aeiou]" (car w)) "an " "a ") (car w) (cdr w)) (format "~a ~as~a" n (car w) (cdr w)))))

;; ------------------------------------------------------------------------------------------------ what the file says about itself

(define (keyword-words s key)          ; of all its lines `#+KEY:`, or #f
  (define all (regexp-match* (pregexp (string-append "(?mi:^[ \t]*#\\+" key ":[ \t]*([^\r\n]*?)[ \t]*\r?$)")) s #:match-select second))
  (and (pair? all) (string-join all " ")))
(define (options-of s)
  (for*/fold ([all (hash)]) ([line (in-list (regexp-match* #px"(?mi:^[ \t]*#\\+options:[ \t]*([^\r\n]*))" s #:match-select second))]
                             [m (in-list (regexp-match* #px"(?:^|(?<=[ \t]))(:|[^\\s:]+):(\\([^)]*\\)|\"[^\"]*\"|\\S*)" line #:match-select rest))])
    (hash-set all (first m) (second m))))

;; The file with `{{{name(a,b)}}}` filled in, from its own `#+MACRO:` lines and what Org knows of itself. One that Emacs would ask Lisp for, or that nobody knows, stays as it is written.
(define (with-macros d [times 5])
  (define s (org-text-text d))
  (define all (nodes-of (org-text-tree d) 'macro))
  (define words-of-macro (if (null? all) void (macros-of s)))
  (define changes
    (for*/list ([m (in-list all)]
                [end (in-value (- (node-end m) (node-blank m)))]
                [new (in-value (words-of-macro (substring s (node-begin m) end)))] #:when new)
      (list (node-begin m) end new)))
  (cond [(or (null? changes) (zero? times)) d]
        [else (with-macros (read-as d (apply-changes s changes)) (sub1 times))]))
;; -> a procedure from a macro as it is written to what it stands for, or #f
(define (macros-of s)
  (define own (for/hash ([x (in-list (regexp-match* #px"(?mi:^[ \t]*#\\+macro:[ \t]+(\\S+)[ \t]*([^\r\n]*?)[ \t]*\r?$)" s #:match-select rest))]) (values (string-downcase (first x)) (second x))))
  (define keywords
    (for/fold ([all (hash)]) ([x (in-list (regexp-match* #px"(?mi:^[ \t]*#\\+([^\\s:]+):[ \t]*([^\r\n]*?)[ \t]*\r?$)" s #:match-select rest))])
      (hash-update all (string-downcase (first x)) (lambda (before) (if before (string-append before " " (second x)) (second x))) #f)))
  (lambda (written) (macro-words own keywords written)))
(define (macro-words macros keywords written)
  (define m (regexp-match #px"^\\{\\{\\{([A-Za-z][-A-Za-z0-9_]*)(?:\\((.*)\\))?\\}\\}\\}$" (regexp-replace* #px"\\s+" written " ")))
  (define name (and m (string-downcase (second m))))
  (define given (if (and m (third m)) (map (lambda (a) (string-trim (string-replace a "\\," ","))) (regexp-split #px"(?<!\\\\)," (third m))) '()))
  (define own (and name (hash-ref macros name #f)))
  (cond [(not name) #f]
        [own (and (not (regexp-match? #px"^\\(eval" own))
                  (regexp-replace* #px"\\$([0-9])" own (lambda (_ n) (define i (string->number n)) (cond [(= i 0) (string-join given ",")] [(<= i (length given)) (list-ref given (sub1 i))] [else ""]))))]
        [(member name '("title" "author" "email" "date")) (hash-ref keywords name "")]
        [(and (string=? name "keyword") (pair? given)) (hash-ref keywords (string-downcase (first given)) "")]
        [(string=? name "results") (and (third m) (third m))]
        [else #f]))

;; ------------------------------------------------------------------------------------------------ headings

(define (headings n) (filter (lambda (c) (eq? (node-type c) 'headline)) (node-children n)))
(define (body-of n) (append* (for/list ([c (in-list (node-children n))] #:when (eq? (node-type c) 'section)) (node-children c))))
(define (tags-named s key usual) (let ([its (keyword-words s key)]) (if its (string-split its) usual)))

;; -> does this heading stay out with all under it; in?: when one above it was chosen by its tag
(define (left-out-headings s d tree options)
  (define select (tags-named s "select_tags" '("export")))
  (define exclude (tags-named s "exclude_tags" '("noexport")))
  (define (tagged? h names) (ormap (lambda (t) (member t names)) (fourth (node-facts h))))
  (define (chosen? h) (or (tagged? h select) (ormap chosen? (headings h))))
  (define only? (ormap chosen? (headings tree)))
  (define done-words (settings-done (org-text-settings d)))
  (define tasks (hash-ref options "tasks" "t"))
  (case-lambda
    [() (values only? (lambda (h) (and (tagged? h select) #t)))]
    [(h in?)
     (define-values (_level state _p tags comment?) (apply values (node-facts h)))
     (or comment? (commented? s h) (tagged? h exclude) (and only? (not in?) (not (chosen? h)))
         (and (equal? (hash-ref options "arch" "headline") "nil") (member "ARCHIVE" tags))
         (string=? (title-of s h) "Footnotes")
         (and state
              (cond [(equal? tasks "nil") #t] [(equal? tasks "todo") (member state done-words)] [(equal? tasks "done") (not (member state done-words))]
                    [(regexp-match #px"^\\((.*)\\)$" tasks) => (lambda (m) (not (member state (map (lambda (w) (string-trim w "\"")) (string-split (second m))))))]
                    [else #f])))]))

(define (sections j out?)
  (define-values (only? tagged-for-it?) (out?))
  (define (under n in?)
    (append* (for/list ([h (in-list (headings n))])
               (define its? (or in? (tagged-for-it? h)))
               (cond [(out? h its?) '()]
                     [(and (equal? (option j "arch" "headline") "headline") (member "ARCHIVE" (fourth (node-facts h)))) (list (list (heading-line j h)))]
                     [else (append (list (list (heading-line j h))) (blocks j (body-of h)) (under h its?))]))))
  (append (if only? '() (blocks j (body-of (job-tree j)))) (under (job-tree j) #f)))

(define (heading-line j h)
  (define-values (level state priority tags _comment) (apply values (node-facts h)))
  (define words (heading-words j h))
  (define all
    (string-join
     (filter (lambda (w) (not (string=? w "")))
             (list (if (and state (on? j "todo")) (if (eq? (job-for j) 'pages) (string-append "**" (escaped state) "**") (escaped state)) "")
                   (if (and priority (asked? j "pri")) (format "[\\#~a]" (if (> priority 64) (string (integer->char priority)) priority)) "")
                   words
                   (if (and (pair? tags) (on? j "tags")) (string-append ":" (string-join (map escaped tags) ":") ":") "")))
     " "))
  (define depth (+ level (job-deeper j)))
  (if (<= depth 6) (string-append (make-string depth #\#) " " all) (string-append "**" all "**")))
(define (title-parts h) (filter (lambda (c) (not (eq? (node-type c) 'section))) (filter (lambda (c) (not (eq? (node-type c) 'headline))) (node-children h))))
(define (heading-words j h)
  (define s (job-s j))
  (define title (let ([t (title-of s h)]) (if (and (pair? (fourth (node-facts h))) (regexp-match? #px"^:\\S+:$" t)) "" t)))   ; tags alone
  (define end (line-end s (node-begin h) (string-length s)))
  (define at (let find ([i (- end (string-length title))]) (cond [(< i (node-begin h)) #f] [(string=? (substring s i (+ i (string-length title))) title) i] [else (find (sub1 i))])))
  (string-replace (if at (inlines j at (+ at (string-length title)) (title-parts h)) "") "\n" " "))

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

;; The results of blocks whose header does not ask for them. That one is asked for and is not there is noted, too.
(define (hidden-results j nodes)
  (let loop ([left nodes])
    (cond [(null? left) '()]
          [(eq? (node-type (first left)) 'src-block)
           (define n (first left))
           (define its (result-of (job-s j) n (and (pair? (rest left)) (second left)) nodes))
           (define hide? (member (exports-of j n) '("code" "none")))
           (unless (or hide? its) (no-result! j))
           (if (and hide? its) (cons its (loop (rest left))) (loop (rest left)))]
          [else (loop (rest left))])))
(define (no-result! j) (set-box! (job-left j) (cons '("result" . " of code, which export does not run") (unbox (job-left j)))))
(define (exports-of j n) (hash-ref ((job-header j) n) ":exports" "code"))

(define (block j n)                    ; -> list of blocks
  (define s (job-s j))
  (define kids (node-children n))
  (define-values (from to) (values (node-inside n) (node-inside-end n)))
  (case (node-type n)
    [(paragraph) (if (or (on? j "<") (not (only-dates? s n))) (paragraph j n) '())]
    [(plain-list) (list (list-lines j n))]
    [(quote-block) (let ([its (apart (blocks j kids))]) (if (null? its) '() (list (for/list ([l (in-list its)]) (if (string=? l "") ">" (string-append "> " l))))))]
    [(center-block special-block dynamic-block) (blocks j kids)]
    [(drawer)
     (define wish (option j "d" "(not \"LOGBOOK\")"))
     (define named (map (lambda (w) (string-downcase (string-trim w #px"[()\"]+"))) (string-split wish)))
     (define name (string-downcase (first (node-facts n))))
     (if (cond [(equal? wish "nil") #f] [(equal? wish "t") #t] [(equal? (first named) "not") (not (member name (rest named)))] [else (member name named)]) (blocks j kids) '())]
    [(src-block)
     (define exports (exports-of j n))
     (if (member exports '("results" "none")) '() (with-caption j n (list (fenced ((job-code j) n) (or (and (pair? (node-facts n)) (first (node-facts n))) "")))))]
    [(example-block) (list (fenced (block-lines s n) ""))]
    [(fixed-width)
     (if (on? j ":")
         (list (fenced (for*/list ([l (in-list (string-split (substring s (node-begin n) (node-end n)) #px"\r?\n" #:trim? #f))] [m (in-value (regexp-match #px"^[ \t]*:(?: (.*)|)$" l))] #:when m) (or (second m) "")) ""))
         '())]
    [(verse-block) (list (verse j n))]
    [(table) (if (on? j "|") (if (equal? (node-facts n) '(org)) (with-caption j n (table j n)) (list (fenced (element-lines s n) ""))) '())]
    [(horizontal-rule) (list (list "***"))]
    [(latex-environment) (if (eq? (job-for j) 'markdown) (list (append (list "$$") (element-lines s n) (list "$$"))) (list (fenced (element-lines s n) "")))]
    [(export-block)
     (define kind (string-downcase (let ([m (regexp-match #px"(?mi:#\\+begin_export[ \t]+(\\S+))" (substring s (node-begin n) (node-end n)))]) (if m (second m) ""))))
     (cond [(raw? j kind) (let ([its (filter (lambda (l) (not (string=? l ""))) (block-lines s n))]) (if (null? its) '() (list its)))]
           [else '()])]
    [(keyword)
     (define-values (key words) (apply values (node-facts n)))
     (if (raw? j (string-downcase key)) (list (list words)) '())]
    [(planning) (if (asked? j "p") (list (list (escaped (string-trim (substring s (node-begin n) (node-end n)))))) '())]
    [(clock) (if (asked? j "c") (list (list (escaped (string-trim (substring s (node-begin n) (node-end n)))))) '())]
    [(property-drawer) (if (asked? j "prop") (list (fenced (for/list ([p (in-list kids)]) (string-append (first (node-facts p)) ": " (second (node-facts p)))) "")) '())]
    [else '()]))                       ; a comment, a definition of a footnote, a line for the diary
;; What is written for one format goes there as it is.
(define (raw? j kind) (member kind (if (eq? (job-for j) 'markdown) '("markdown" "md" "html") '("markdown" "md"))))
(define (element-lines s n)            ; without the lines `#+NAME:` before it
  (define all (string-split (string-trim (substring s (node-begin n) (node-end n)) #px"[\r\n]+" #:left? #f) #px"\r?\n" #:trim? #f))
  (dropf all (lambda (l) (regexp-match? #px"^[ \t]*#\\+" l))))

(define (fenced lines language)
  (define longest (apply max 2 (map string-length (append* (for/list ([l (in-list lines)]) (regexp-match* #rx"`+" l))))))
  (define fence (make-string (add1 longest) #\`))
  (append (list (string-append fence (regexp-replace* #px"[`\\s]" language ""))) lines (list fence)))

(define (caption-of s n)
  (define head (regexp-match #px"^(?:[ \t]*#\\+[A-Za-z_]+(?:\\[[^\r\n]*\\])?:[^\r\n]*\r?\n)+" (substring s (node-begin n) (node-end n))))
  (define all (if head (regexp-match* #px"(?mi:^[ \t]*#\\+caption(?:\\[[^\r\n]*?\\])?:[ \t]*([^\r\n]*?)[ \t]*\r?$)" (car head) #:match-select second) '()))
  (and (pair? all) (string-join all " ")))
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
(define (only-dates? s n)
  (define-values (rest-of-it at)
    (for/fold ([all ""] [at (node-inside n)]) ([k (in-list (node-children n))])
      (values (string-append all (substring s at (node-begin k)) (if (eq? (node-type k) 'timestamp) "" "x")) (node-end k))))
  (and (pair? (node-children n)) (string=? "" (string-trim (string-append rest-of-it (substring s at (node-inside-end n)))))))
;; The file of the picture that is all there is in a paragraph, or #f.
(define (only-picture j n)
  (define s (job-s j))
  (define kids (node-children n))
  (and (eq? (node-type n) 'paragraph) (= 1 (length kids)) (eq? (node-type (first kids)) 'link)
       (string=? "" (string-trim (string-append (substring s (node-inside n) (node-begin (first kids))) (substring s (node-end (first kids)) (node-inside-end n)))))
       (not (node-inside (first kids)))
       (picture-file (link-address j (first kids)))))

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
(define (item-tag s i)                 ; where the words before `::` stand, or #f
  (define line (substring s (node-begin i) (line-end s (node-begin i) (string-length s))))
  (define m (regexp-match-positions #px"^[ \t]*[-+*][ \t]+(?:\\[@[^]]*\\][ \t]*)?(?>(?:\\[[ Xx-]\\][ \t]+)?)(.*)[ \t]+::(?:[ \t]+|\r?$)" line))
  (and m (cons (+ (node-begin i) (car (second m))) (+ (node-begin i) (cdr (second m))))))

;; ---- tables

(define (table j n)
  (define s (job-s j))
  (define rows
    (for/list ([r (in-list (node-children n))])
      (if (equal? (node-facts r) '(rule)) 'rule
          (for/list ([c (in-list (node-children r))])
            (if (node-inside c) (cons (string-trim (substring s (node-inside c) (node-inside-end c))) (string-trim (string-replace (inlines j (node-inside c) (node-inside-end c) (node-children c) #:cell? #t) "\n" " "))) (cons "" ""))))))
  (define (cells? r) (not (eq? r 'rule)))
  (define full (filter cells? rows))
  ;; A first column of marks only is for Org itself, and so are the rows that it marks.
  (define special? (and (pair? full) (andmap (lambda (r) (or (null? r) (member (car (first r)) '("" "/" "#" "!" "$" "*" "_" "^")))) full) (ormap (lambda (r) (and (pair? r) (not (string=? "" (car (first r)))))) full)))
  (define (width-row? r) (and (ormap (lambda (c) (not (string=? "" (car c)))) r) (andmap (lambda (c) (regexp-match? #px"^(?:|<[lrc]?[0-9]*>)$" (car c))) r)))
  (define kept
    (for/list ([r (in-list rows)] #:unless (and (pair? r) (or (string=? "/" (car (first r))) (and special? (member (car (first r)) '("!" "$" "_" "^"))) (width-row? (if special? (rest r) r)))))
      (if (and (pair? r) special?) (rest r) r)))
  (define wide (apply max 0 (map length (filter cells? kept))))
  (define-values (head body)
    (let*-values ([(all) (dropf kept (lambda (r) (eq? r 'rule)))] [(first-ones others) (splitf-at all cells?)])
      (if (ormap cells? others) (values first-ones (filter cells? others)) (values '() first-ones))))
  (define sides
    (for/list ([i (in-range wide)])
      (define its (for*/list ([r (in-list full)] [r (in-value (if (and special? (pair? r)) (rest r) r))] #:when (< i (length r))) (car (list-ref r i))))
      (define said (for*/fold ([said #f]) ([c (in-list its)] [m (in-value (regexp-match #px"^<([lrc])[0-9]*>$" c))] #:when m) (second m)))
      (define words (filter (lambda (c) (not (regexp-match? #px"^(?:|<[lrc]?[0-9]*>)$" c))) its))
      (cond [said said]
            [(and (pair? words) (>= (/ (count (lambda (c) (regexp-match? number-rx c)) words) (length words)) 1/2)) "r"]
            [else "l"])))
  (define (line cells) (string-append "| " (string-join cells " | ") " |"))
  (define (padded r) (append (map cdr r) (make-list (- wide (length r)) "")))
  (cond
    [(or (zero? wide) (null? kept)) '()]
    [else
     (define top (if (null? head) (make-list wide "") (for/list ([i (in-range wide)]) (string-join (filter (lambda (w) (not (string=? w ""))) (for/list ([r (in-list head)]) (list-ref (padded r) i))) "<br>"))))
     (list (append (list (line top) (line (for/list ([x (in-list sides)]) (case x [("r") "---:"] [("c") ":---:"] [else "---"]))))
                   (for/list ([r (in-list body)]) (line (padded r)))))]))
(define number-rx #px"^(?:[<>]?[-+^.0-9]*[0-9][-+^.0-9eEdDx()%:]*|[<>]?[-+]?0[xX][0-9a-fA-F.]+|nan|[-+u]?inf)$")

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
         (cond [(node? n) (list (list (inlines j (node-inside n) (node-inside-end n) (node-children n))))]
               [else (define d (hash-ref definitions n #f)) (if d (blocks j (node-children d)) '())]))
       ;; In a note of Rackmac a footnote is one paragraph
       (define lines (cond [(eq? (job-for j) 'markdown) (apart there)]
                           [else (define all (filter (lambda (l) (not (string=? l ""))) (append* (for/list ([b (in-list there)]) (reverse (cons (string-append (last b) "\\") (rest (reverse b))))))))
                                 (for/list ([l (in-list all)] [i (in-naturals 1)]) (if (= i (length all)) (substring l 0 (sub1 (string-length l))) (string-trim l #px"[ \t]+" #:right? #f)))]))
       (define first-line (string-append "[^" (number->string (add1 done)) "]:"))
       (cons (if (null? lines) (list first-line)
                 (cons (string-append first-line " " (first lines)) (for/list ([l (in-list (rest lines))]) (if (string=? l "") "" (string-append "    " l)))))
             (loop (add1 done)))])))
;; its: the label, or for a note without one the node of its mark. A note that is written at its mark is known by its label, too.
(define (note-number j label n)
  (define all (unbox (job-notes j)))
  (define key (or label n))
  (define at (index-where all (lambda (x) (equal? (car x) key))))
  (cond [at (define old (list-ref all at))
            (when (and (string? (cdr old)) (node-inside n)) (set-box! (job-notes j) (list-set all at (cons key n))))
            (- (length all) at)]
        [else (set-box! (job-notes j) (cons (cons key (if (node-inside n) n label)) all)) (add1 (length all))]))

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
  (define closed (regexp-replace* #px"(?<!\\\\)(\\[\\^[0-9]+\\])(?=[(:]|\\[(?!\\^))" all "\\1\\\\"))       ; or the mark of a footnote would be the words of a link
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
     (define m (regexp-match #px"^src_([^\\s[{]+)(?:\\[([^]]*)\\])?\\{(.*)\\}$" raw))
     (define shown? (and m (third m) (regexp-match? #px":exports\\s+(?:code|both)" (third m))))
     (define result? (regexp-match? #px"^[ \t]*(?:\\{\\{\\{results\\(|[=~])" (substring s end (string-length s))))
     (cond [shown? (code-words (fourth m) cell?)]
           [(regexp-match? #px":exports\\s+none" raw) ""]
           [result? ""]
           [else (no-result! j) (if m (code-words (fourth m) cell?) "")])]
    [else (plainly)]))                 ; a macro that nobody knows, a citation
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

;; ---- links

(define (link-address j n)
  (define s (job-s j))
  (define raw (substring s (node-begin n) (- (node-end n) (node-blank n))))
  (define bracket (regexp-match #px"^\\[\\[(.*?)\\](?:\\[|\\]$)" raw))
  (whole-address (unescaped (cond [bracket (second bracket)] [(regexp-match #px"^<(.*)>$" raw) => second] [else raw])) (settings-abbreviations (org-text-settings (job-d j)))))
(define (picture-file address)
  (define m (or (regexp-match #px"^(?i:file(?:[+](?:sys|emacs))?):(.*)$" address) (regexp-match #px"^((?:[.]{0,2}|~)/.*)$" address)))
  (and m (regexp-match? #px"(?i:[.](?:png|jpe?g|gif|svg|webp|bmp|tiff?|avif))$" (second m)) (second m)))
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
