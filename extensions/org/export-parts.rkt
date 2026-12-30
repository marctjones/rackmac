#lang rackmac/part
;; What every export of an Org file goes by, whatever it writes (export.rkt, latex.rkt): the options, the macros, which headings and results go along, what a table is without the marks
;; that are for Org itself, and which footnotes were met. Nothing is run. It knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt" "edits.rkt" "links.rkt" "code.rkt" "include.rkt" "citations.rkt")
(provide (struct-out exported) (struct-out job) (struct-out part) begin-export left-out outline-of with-text option on? asked? keyword-words title-place title-parts
         in-note? hidden-results no-result! exports-of element-lines fixed-lines export-kind drawer-shown? caption-of only-dates? only-picture item-tag table-shape inline-code note-number link-address picture-file)

;; text: what was written. title: what `#+TITLE:` says, or #f. pictures: the files that are shown. missing: what could not go along, each a few words such as "2 results of code that is not run here".
(struct exported (text title missing) #:transparent)

;; What the writing of one file goes by. for: 'markdown, 'latex, or 'pages for what becomes a Word file or a web page, where a reader never sees the marks. options: of `#+OPTIONS:`, name -> words.
;; notes: a box of the labels of the footnotes met so far, the latest first. left: a box of what is left out. header: what the header of a block of code says.
;; code: the lines of a block, with those of other blocks that it takes into it. sources: how the file cites (citations.rkt).
(struct job (s d tree for options character notes left header code sources))
(define (with-text j s d) (job s d (org-text-tree d) (job-for j) (job-options j) (job-character j) (job-notes j) (job-left j) (job-header j) (job-code j) (job-sources j)))
(define (option j name usual) (hash-ref (job-options j) name usual))
(define (on? j name) (not (equal? (option j name "t") "nil")))
(define (asked? j name) (not (equal? (option j name "nil") "nil")))

;; d: the file. file: what gives the files that it includes (include.rkt). -> the job, the title or #f, and which files were not there
(define (begin-export d0 character for file)
  (define-values (with-files not-there) (with-includes d0 file))
  (define d (with-macros (if (string? with-files) (read-as d0 with-files) d0)))
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define header (headers-of s tree))
  (define references (references-of s (nodes-of tree 'src-block) header))
  (define (code n) (let-values ([(lines _unknown) (references (block-lines s n) n 'export)]) lines))
  (define title (keyword-words s "title"))
  (define cites (sources-of s for file))
  (define (job-with cites) (job s d tree for (options-of s) character (box '()) (box '()) header code cites))
  (values (job-with (with-cited cites (cited-keys (job-with cites)))) (and title (not (string=? title "")) title) not-there))
(define (cited-keys j)                 ; in what goes along, and in all footnotes
  (define-values (first-ones parts) (outline-of j))
  (define (under p) (append (title-parts (part-heading p)) (part-elements p) (append* (map under (part-parts p)))))
  (define all (append first-ones (append* (map under parts)) (nodes-of (job-tree j) 'footnote-definition)))
  (for*/list ([n (in-list all)] [r (in-list (nodes-of n 'citation-reference))]) (first (node-facts r))))
(define (left-out j not-there) (append (remove-duplicates not-there) (unbox (sources-missing (job-sources j))) (counted (reverse (unbox (job-left j))))))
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
(define (title-parts h) (filter (lambda (c) (not (eq? (node-type c) 'section))) (filter (lambda (c) (not (eq? (node-type c) 'headline))) (node-children h))))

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
(define (element-lines s n)            ; without the lines `#+NAME:` before it
  (define all (string-split (string-trim (substring s (node-begin n) (node-end n)) #px"[\r\n]+" #:left? #f) #px"\r?\n" #:trim? #f))
  (dropf all (lambda (l) (regexp-match? #px"^[ \t]*#\\+" l))))

(define (caption-of s n)
  (define head (regexp-match #px"^(?:[ \t]*#\\+[A-Za-z_]+(?:\\[[^\r\n]*\\])?:[^\r\n]*\r?\n)+" (substring s (node-begin n) (node-end n))))
  (define all (if head (regexp-match* #px"(?mi:^[ \t]*#\\+caption(?:\\[[^\r\n]*?\\])?:[ \t]*([^\r\n]*?)[ \t]*\r?$)" (car head) #:match-select second) '()))
  (and (pair? all) (string-join all " ")))
(define (only-dates? s n)
  (define-values (rest-of-it at)
    (for/fold ([all ""] [at (node-inside n)]) ([k (in-list (node-children n))])
      (values (string-append all (substring s at (node-begin k)) (if (eq? (node-type k) 'timestamp) "" "x")) (node-end k))))
  (and (pair? (node-children n)) (string=? "" (string-trim (string-append rest-of-it (substring s at (node-inside-end n)))))))
;; The file of the picture that is all there is in a paragraph, or #f.
(define (only-picture j n [endings pictures])
  (define s (job-s j))
  (define kids (node-children n))
  (and (eq? (node-type n) 'paragraph) (= 1 (length kids)) (eq? (node-type (first kids)) 'link)
       (string=? "" (string-trim (string-append (substring s (node-inside n) (node-begin (first kids))) (substring s (node-end (first kids)) (node-inside-end n)))))
       (not (node-inside (first kids)))
       (picture-file (link-address j (first kids)) endings)))
(define (item-tag s i)                 ; where the words before `::` stand, or #f
  (define line (substring s (node-begin i) (line-end s (node-begin i) (string-length s))))
  (define m (regexp-match-positions #px"^[ \t]*[-+*][ \t]+(?:\\[@[^]]*\\][ \t]*)?(?>(?:\\[[ Xx-]\\][ \t]+)?)(.*)[ \t]+::(?:[ \t]+|\r?$)" line))
  (and m (cons (+ (node-begin i) (car (second m))) (+ (node-begin i) (cdr (second m))))))
(define number-rx #px"^(?:[<>]?[-+^.0-9]*[0-9][-+^.0-9eEdDx()%:]*|[<>]?[-+]?0[xX][0-9a-fA-F.]+|nan|[-+u]?inf)$")
;; Does n stand in a footnote?
(define (in-note? j n)
  (define (holds? x) (and (<= (node-begin x) (node-begin n)) (< (node-begin n) (node-end x))))
  (ormap (lambda (type) (ormap holds? (nodes-of (job-tree j) type))) '(footnote-definition footnote-reference)))
;; its: the label, or for a note without one the node of its mark. A note that is written at its mark is known by its label, too.
(define (note-number j label n)
  (define all (unbox (job-notes j)))
  (define key (or label n))
  (define at (index-where all (lambda (x) (equal? (car x) key))))
  (cond [at (define old (list-ref all at))
            (when (and (string? (cdr old)) (node-inside n)) (set-box! (job-notes j) (list-set all at (cons key n))))
            (- (length all) at)]
        [else (set-box! (job-notes j) (cons (cons key (if (node-inside n) n label)) all)) (add1 (length all))]))

;; ---- links

(define (link-address j n)
  (define s (job-s j))
  (define raw (substring s (node-begin n) (- (node-end n) (node-blank n))))
  (define bracket (regexp-match #px"^\\[\\[(.*?)\\](?:\\[|\\]$)" raw))
  (whole-address (unescaped (cond [bracket (second bracket)] [(regexp-match #px"^<(.*)>$" raw) => second] [else raw])) (settings-abbreviations (org-text-settings (job-d j)))))
(define pictures #px"(?i:[.](?:png|jpe?g|gif|svg|webp|bmp|tiff?|avif))$")
(define (picture-file address [endings pictures])
  (define m (or (regexp-match #px"^(?i:file(?:[+](?:sys|emacs))?):(.*)$" address) (regexp-match #px"^((?:[.]{0,2}|~)/.*)$" address)))
  (and m (regexp-match? endings (second m)) (second m)))

;; A heading that goes along. depth: 1 for the highest that does. elements: what is under it before the next heading. parts: the headings under it.
(struct part (heading depth elements parts))
;; -> the elements before the first heading, and the headings
(define (outline-of j)
  (define tree (job-tree j))
  (define out? (left-out-headings (job-s j) (job-d j) tree (job-options j)))
  (define-values (only? tagged-for-it?) (out?))
  (define highest (apply min 99 (for/list ([h (in-list (headings tree))] #:unless (out? h #f)) (first (node-facts h)))))
  (define alone? (equal? (option j "arch" "headline") "headline"))
  (define (under n in?)
    (for*/list ([h (in-list (headings n))] [its? (in-value (or in? (tagged-for-it? h)))] #:unless (out? h its?))
      (define archived? (and alone? (member "ARCHIVE" (fourth (node-facts h)))))
      (part h (- (first (node-facts h)) (sub1 highest)) (if archived? '() (body-of h)) (if archived? '() (under h its?)))))
  (values (if only? '() (body-of tree)) (under tree #f)))
;; Where the words of a heading stand, or #f twice
(define (title-place j h)
  (define s (job-s j))
  (define title (let ([t (title-of s h)]) (if (and (pair? (fourth (node-facts h))) (regexp-match? #px"^:\\S+:$" t)) "" t)))   ; tags alone
  (define end (line-end s (node-begin h) (string-length s)))
  (define at (let find ([i (- end (string-length title))]) (cond [(< i (node-begin h)) #f] [(string=? (substring s i (+ i (string-length title))) title) i] [else (find (sub1 i))])))
  (values at (and at (+ at (string-length title)))))

(define (drawer-shown? j n)
  (define wish (option j "d" "(not \"LOGBOOK\")"))
  (define named (map (lambda (w) (string-downcase (string-trim w #px"[()\"]+"))) (string-split wish)))
  (define name (string-downcase (first (node-facts n))))
  (cond [(equal? wish "nil") #f] [(equal? wish "t") #t] [(equal? (first named) "not") (not (member name (rest named)))] [else (and (member name named) #t)]))
(define (export-kind s n) (string-downcase (let ([m (regexp-match #px"(?mi:#\\+begin_export[ \t]+(\\S+))" (substring s (node-begin n) (node-end n)))]) (if m (second m) ""))))
(define (fixed-lines s n)              ; of an element whose lines begin with a colon
  (for*/list ([l (in-list (string-split (substring s (node-begin n) (node-end n)) #px"\r?\n" #:trim? #f))] [m (in-value (regexp-match #px"^[ \t]*:(?: (.*)|)$" l))] #:when m) (or (second m) "")))
;; The code of `src_x{...}` where it shows, or #f. end: where it ends in the file.
(define (inline-code j raw end)
  (define s (job-s j))
  (define m (regexp-match #px"^src_([^\\s[{]+)(?:\\[([^]]*)\\])?\\{(.*)\\}$" raw))
  (define shown? (and m (third m) (regexp-match? #px":exports\\s+(?:code|both)" (third m))))
  (define result? (regexp-match? #px"^[ \t]*(?:\\{\\{\\{results\\(|[=~])" (substring s end (string-length s))))
  (cond [shown? (fourth m)]
        [(or (regexp-match? #px":exports\\s+none" raw) result?) #f]
        [else (no-result! j) (and m (fourth m))]))

;; -> the rows, each 'rule or a list of cells; the side that each column goes to, "l", "c" or "r"; and for each column whether a line is asked for before it and after it
(define (table-shape j n)
  (define s (job-s j))
  (define (words-in c) (if (node-inside c) (string-trim (substring s (node-inside c) (node-inside-end c))) ""))
  (define rows (for/list ([r (in-list (node-children n))]) (if (equal? (node-facts r) '(rule)) 'rule (node-children r))))
  (define (cells? r) (not (eq? r 'rule)))
  (define full (filter cells? rows))
  ;; A first column of marks only is for Org itself, and so are the rows that it marks.
  (define special? (and (pair? full) (andmap (lambda (r) (or (null? r) (member (words-in (first r)) '("" "/" "#" "!" "$" "*" "_" "^")))) full) (ormap (lambda (r) (and (pair? r) (not (string=? "" (words-in (first r)))))) full)))
  (define (width-row? r) (and (ormap (lambda (c) (not (string=? "" (words-in c)))) r) (andmap (lambda (c) (regexp-match? #px"^(?:|<[lrc]?[0-9]*>)$" (words-in c))) r)))
  (define kept
    (for/list ([r (in-list rows)] #:unless (and (pair? r) (or (string=? "/" (words-in (first r))) (and special? (member (words-in (first r)) '("!" "$" "_" "^"))) (width-row? (if special? (rest r) r)))))
      (if (and (pair? r) special?) (rest r) r)))
  (define wide (apply max 0 (map length (filter cells? kept))))
  (define (column i rows) (for*/list ([r (in-list rows)] [r (in-value (if (and special? (pair? r)) (rest r) r))] #:when (< i (length r))) (words-in (list-ref r i))))
  (define sides
    (for/list ([i (in-range wide)])
      (define its (column i full))
      (define said (for*/fold ([said #f]) ([c (in-list its)] [m (in-value (regexp-match #px"^<([lrc])[0-9]*>$" c))] #:when m) (second m)))
      (define words (filter (lambda (c) (not (regexp-match? #px"^(?:|<[lrc]?[0-9]*>)$" c))) its))
      (cond [said said]
            [(and (pair? words) (>= (/ (count (lambda (c) (regexp-match? number-rx c)) words) (length words)) 1/2)) "r"]
            [else "l"])))
  (define groups (filter (lambda (r) (and (pair? r) (string=? "/" (words-in (first r))))) full))
  (define lines (for/list ([i (in-range wide)]) (define its (if special? (column i groups) '())) (cons (and (ormap (lambda (c) (member c '("<" "<>"))) its) #t) (and (ormap (lambda (c) (member c '(">" "<>"))) its) #t))))
  (values kept sides lines))
