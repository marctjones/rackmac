#lang rackmac/part
;; Which code a block runs, and how its result stands in the file. Nothing is run here (code-commands.rkt asks Rackmac for that), and it knows nothing of Rackmac. What a result looks like
;; is as Emacs writes it, so that a file reads the same in both.
(require racket/list racket/string "parser.rkt" "edits.rkt" "tables.rkt" "code.rkt" "languages.rkt" "printed-tables.rkt")
(provide code-at result-put variables)

;; The code of the block around `place`: (list language text which), where which is how many blocks before it would run the same; or a text that says why nothing is run.
;; The text is all that runs: with the values of `:var` in it, and with what gives the value of a block, which Org takes in most languages for the body of a function.
(define (code-at d place)
  (define tree (org-text-tree d))
  (define n (findf (lambda (n) (at-place? n place)) (nodes-of tree 'src-block)))
  (define on? (and n (<= place (- (node-end n) (min 1 (node-blank n))))))
  (cond [(not on?) "There is no code to run at the caret. Click in a block that starts with #+begin_src python or #+begin_src sh."]
        [else (define its (block-code d n))
              (if (string? its) its
                  (append its (list (index-of (map node-begin (same-blocks d its)) (node-begin n)))))]))
(define (same-blocks d its) (filter (lambda (n) (equal? its (block-code d n))) (nodes-of (org-text-tree d) 'src-block)))

(define (said header key) (hash-ref header key ""))
(define (words-said header key) (string-split (string-downcase (said header key))))

;; -> (list language text), or a text that says why not. What a header asks for that would change what runs, and is not known here, stops it.
(define (block-code d n)
  (define s (org-text-text d))
  (define language (language-of n))
  (define header-of (headers-of s (org-text-tree d)))
  (define header (header-of n))
  (define own (block-lines s n))
  (define-values (lines unknown)       ; with the code of other blocks that it names
    (if (and (hash-has-key? header ":noweb") (ormap (lambda (l) (regexp-match? reference-rx l)) own))
        ((references-of s (nodes-of (org-text-tree d) 'src-block) header-of) own n 'run)
        (values own '())))
  (define body (string-join lines "\n"))
  (define shell (and language (shell? language)))
  (define asks (for/first ([key (in-list '(":session" ":dir" ":file" ":file-ext" ":output-dir" ":stdin" ":python" ":cmd" ":cmdline" ":prologue" ":epilogue" ":return" ":colnames" ":rownames" ":hlines" ":post" ":async"))]
                           #:unless (or (and shell (member key '(":dir" ":file" ":stdin" ":cmdline" ":prologue" ":epilogue" ":colnames" ":rownames" ":hlines")))
                                        (and (equal? language "r") (string=? key ":colnames"))
                                        (member (string-trim (said header key)) '("" "none" "no"))))
                 key))
  (define values-of (variables d (said header ":var") #:heads? (and (equal? language "r") (heads? header))))
  (define file? (ormap (lambda (w) (member w '("file" "graphics" "link"))) (words-said header ":results")))
  (cond
    [(not language) (format "Rackmac runs ~a. The block stays as it is." (language-title))]
    [(ormap (lambda (w) (member w '("no" "never"))) (words-said header ":eval")) "The header of this block says :eval no, so it is not run."]
    [asks (format "The header of this block has ~a, which Rackmac does not know here. The block is not run." asks)]
    [(and file? (not shell)) "This block writes a file, and code that Rackmac runs cannot, but for a shell\u2019s. It is not run."]
    [(pair? unknown) (format "This block takes the code of \u201C~a\u201D into it, and no block has that name. It is not run." (first unknown))]
    [(string=? "" (string-trim body)) "The block is empty."]
    [(string? values-of) values-of]
    [shell (define its (shell-code d header (given language values-of) body)) (if (pair? its) (list language (first its)) its)]
    [(string=? language "racket")
     (define m (regexp-match #px"^((?:\\s|;[^\n]*\n)*#lang[^\n]*\n)(.*)$" body))
     (list language (string-join (append (if m (list (string-trim (second m) "\n" #:left? #f)) '()) (given language values-of) (list (if m (third m) body))) "\n"))]
    [else
     (define all (append (given language values-of) (list body)))
     (list language (if (value? header) (for-value language (if (string=? language "python") (map moved-in all) all) (heads? header)) (string-join all "\n")))]))
(define (value? header) (not (member "output" (words-said header ":results"))))
(define (heads? header) (string=? "yes" (string-trim (string-downcase (said header ":colnames")))))
;; Four places in, but for the lines that go on with a text in three quotes, which would change.
(define (moved-in body)
  (define-values (lines _open)
    (for/fold ([lines '()] [open #f]) ([l (in-list (string-split body "\n" #:trim? #f))])
      (values (cons (if (or open (string=? (string-trim l) "")) l (string-append "    " l)) lines) (open-after l open))))
  (string-join (reverse lines) "\n"))
(define (open-after l open)            ; the quotes of a text that is not closed at the end of the line, or #f
  (let loop ([i 0] [open open])
    (define rest-of-it (substring l (min i (string-length l))))
    (define m (if open
                  (regexp-match-positions (regexp (string-append "\\\\.|" open)) rest-of-it)
                  (regexp-match-positions #px"#.*$|\"\"\"|'''|\"(?:\\\\.|[^\"\\\\])*\"|'(?:\\\\.|[^'\\\\])*'" rest-of-it)))
    (cond [(not m) open]
          [else (define found (substring rest-of-it (caar m) (cdar m)))
                (loop (+ i (cdar m)) (cond [open (if (string=? found open) #f open)] [(member found '("\"\"\"" "'''")) found] [else #f]))])))

;; A shell's code has all that the header asks for in it as text: where it runs, what it is given, and the file that it prints into. -> (list text), or a text that says why not
(define (shell-code d header first-lines body)
  (define (own key) (regexp-replace #px"^\"([^\"]*)\"$" (string-trim (said header key)) "\\1"))
  (define (asked? key) (not (member (own key) '("" "no" "none"))))
  (define folder (and (asked? ":dir") (own ":dir")))
  (define input (and (asked? ":stdin") (value-of d (string-trim (said header ":stdin")))))
  (define (place p) (cond [(string=? p "~") p] [(string-prefix? p "~/") (string-append "~/" (in-single-quotes (substring p 2)))] [else (in-single-quotes p)]))
  (cond
    [(and folder (regexp-match? #px"^/[-A-Za-z0-9]+:" folder)) "This block runs on another computer, which Rackmac cannot do. It is not run."]
    [(and folder (regexp-match? #px"^[('`]" folder)) "The folder of this block is worked out in Emacs Lisp, which Rackmac does not run. The block is not run."]
    [(and folder (into-file? header)) "Rackmac does not know :dir and :file together. The block is not run."]
    [(and (asked? ":stdin") (not input)) "Rackmac cannot give the block what :stdin asks for: nothing in this file has that name. It is not run."]
    [else
     (define input-text (and input (in-lines input)))
     (define end (and input-text (let new ([name "END"]) (if (member name (string-split input-text "\n")) (new (string-append name "_")) name))))
     (define (line . parts) (list (string-append* parts)))
     (list (string-join
            (append (if folder (append (if (member (own ":mkdirp") '("yes" "t")) (line "mkdir -p " (place folder)) '()) (line "cd " (place folder) " || exit")) '())
                    (if (asked? ":cmdline") (line "set -- " (own ":cmdline")) '())
                    (if input-text (line "exec <<'" end "'\n" input-text "\n" end) '())
                    (if (and (asked? ":file") (into-file? header)) (line "exec >" (place (own ":file"))) '())
                    (if (asked? ":prologue") (line (own ":prologue")) '())
                    first-lines (list body)
                    (if (asked? ":epilogue") (line (own ":epilogue")) '()))
            "\n"))]))
(define (into-file? header) (let ([asked (words-said header ":results")]) (and (member "file" asked) (not (member "link" asked)) (not (member "graphics" asked)))))

;; ------------------------------------------------------------------------------------------------ :var

;; -> list of (name . value): a number, a text or a list of these; or a text that says why not. A value is written there, or is the name of a table, a list or a result in the file.
(define (variables d words #:heads? [heads? #f])
  (define all (regexp-match* #px"([A-Za-z_][-A-Za-z0-9_]*)[ \t]*=[ \t]*(\"(?:\\\\.|[^\"\\\\])*\"|[^ \t,]+)[ \t]*,?" words #:match-select rest))
  (define left (string-trim (regexp-replace* #px"([A-Za-z_][-A-Za-z0-9_]*)[ \t]*=[ \t]*(\"(?:\\\\.|[^\"\\\\])*\"|[^ \t,]+)[ \t]*,?" words "")))
  (define its (for/list ([v (in-list all)]) (cons (first v) (value-of d (second v) heads?))))
  (define unknown (findf (lambda (v) (not (cdr v))) (map (lambda (v i) (cons (second v) (cdr i))) all its)))
  (cond [(not (string=? left "")) (format "Rackmac cannot read what :var says at \u201C~a\u201D. The block is not run." left)]
        [unknown (format "Rackmac cannot give the block what :var asks for, \u201C~a\u201D: it is not a number, a text in quotes, or the name of a table, a list or a result in this file." (car unknown))]
        [else its]))
(define number-rx #px"^[-+]?(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:[eE][-+]?[0-9]+)?$")
(define (as-value words) (if (regexp-match? number-rx words) (list 'number words) words))
(define (value-of d words [heads? #f])
  (define s (org-text-text d))
  (cond
    [(regexp-match #px"^\"(.*)\"$" words) => (lambda (m) (regexp-replace* #px"\\\\(.)" (second m) (lambda (_ c) (cond [(string=? c "n") "\n"] [(string=? c "t") "\t"] [else c]))))]
    [(regexp-match? number-rx words) (as-value words)]
    [(regexp-match? #px"^[\\w][-\\w ]*$" words)
     (define tree (org-text-tree d))
     (define (called? n) (regexp-match? (pregexp (string-append "^(?:[ \t]*#\\+[^\r\n]*\r?\n)*?[ \t]*#\\+(?i:name|results(?:\\[[^]\r\n]*\\])?):[ \t]*" (regexp-quote words) "[ \t]*\r?\n")) (substring s (node-begin n) (node-end n))))
     (define n (for*/first ([type (in-list '(table plain-list fixed-width example-block))] [n (in-list (nodes-of tree type))] #:when (called? n)) n))
     (case (and n (node-type n))
       [(table)
        (define rows (for/list ([r (in-list (node-children n))]) (if (equal? (node-facts r) '(rule)) 'rule (for/list ([c (in-list (node-children r))]) (as-value (cell-words s c))))))
        (define after (memq 'rule rows))
        ;; what is above the first line is the head of the table, and only R is given it
        (define head? (and after (ormap pair? after) (pair? (first rows))))
        (append (if (and head? heads?) (list (cons 'head (for/list ([c (in-list (first rows))]) (if (pair? c) (second c) c)))) '()) (filter pair? (if head? after rows)))]
       [(plain-list) (for/list ([i (in-list (node-children n))]) (as-value (let ([p (findf (lambda (c) (eq? (node-type c) 'paragraph)) (node-children i))]) (if p (string-trim (substring s (node-inside p) (node-inside-end p))) ""))))]
       [(fixed-width) (define lines (for*/list ([l (in-list (string-split (substring s (node-begin n) (node-end n)) #px"\r?\n"))] [m (in-value (regexp-match #px"^[ \t]*:(?: (.*)|)$" l))] #:when m) (or (second m) "")))
                      (as-value (string-join lines "\n"))]
       [(example-block) (string-append (block-words s n) "\n")]
       [else #f])]
    [else #f]))
(define (cell-words s c) (if (node-inside c) (string-trim (substring s (node-inside c) (node-inside-end c))) ""))

;; ------------------------------------------------------------------------------------------------ the result

;; The changes that put what the code printed into the file, or a text that says why they cannot be; `noted` when nothing goes there, or when there is more to say.
;; its: what code-at gave. why: why it ended early, or #f.
(define (result-put d its printed why)
  (define s (org-text-text d))
  (define-values (language code which) (apply values its))
  (define same (same-blocks d (list language code)))
  (define n (and which (< which (length same)) (list-ref same which)))
  (define header (and n ((headers-of s (org-text-tree d)) n)))
  (define asked (if n (words-said header ":results") '()))
  (define (asks? . words) (ormap (lambda (w) (member w asked)) words))
  (cond
    [(not n) "The code ended, but its block was changed, so the result was not put into the file."]
    [(asks? "silent" "none") (noted '() (if (string=? printed "") "The code ended." (format "The code gave: ~a" (first (string-split printed "\n")))))]
    [else
     (define value-asked? (and (not (string=? language "racket")) (value? header) (not why)))
     (define newline (newline-at s (node-begin n)))
     (define lines (string-split (string-append printed (if why (string-append (if (string=? printed "") "" "\n") why) "")) "\n" #:trim? #f))
     (define file (and (shell? language) (asks? "file") (let ([own (string-trim (string-trim (said header ":file")) "\"")]) (if (string=? own "") (string-trim printed) own))))
     (define its-lines (if (and file (not why) (not (string=? file ""))) (list (string-append "[[file:" file "]]")) (if (string=? (string-append printed (or why "")) "") '() (result-lines lines asked (string-trim (said header ":wrap")) value-asked? (heads? header) language))))
     (define changes (result-changes d n its-lines asked newline))
     (if (and value-asked? (member printed '("None" "nil" "undefined")) (not (regexp-match? #px"(?m:^\\s*return\\b)" (block-words s n))))
         (noted changes "The code returned nothing. With :results output on its first line it gives what it prints.")
         changes)]))

(define (result-lines printed asked wrap value? heads? language)
  (define (asks? . words) (ormap (lambda (w) (member w asked)) words))
  (define data? (and value? (not (asks? "verbatim" "scalar" "raw" "drawer" "org" "html" "latex" "code" "pp")) (string=? wrap "")))
  (define rows (and data? (or (shell? language) (string=? language "r")) (printed-table (string-join printed "\n") (if (shell? language) #f "\t"))))
  (define one-cell? (and rows (= (length rows) 1) (= (length (first rows)) 1)))      ; which is no table
  (define lines (cond [(not one-cell?) printed] [(string=? "" (first (first rows))) '()] [else (first rows)]))
  (define text (string-join lines "\n"))
  (define listed
    (cond [(or (not data?) one-cell?) #f]
          [(not rows) (let ([its (python-list text (none-in language))])      ; of Perl, Org puts a flat list into a column
                        (if (and its (string=? language "perl")) (map (lambda (r) (if (pair? r) r (list r))) its) its))]
          [(and heads? (string=? language "r") (pair? rows) (pair? (rest rows))) (list* (first rows) 'rule (rest rows))]
          [else rows]))
  (define (between from to) (append (list from) (commas lines) (list to)))
  (cond
    [(not (string=? wrap "")) (let ([name (first (string-split wrap))]) (append (list (string-append "#+begin_" wrap)) (if (member (string-downcase name) '("src" "example" "export")) (commas lines) lines) (list (string-append "#+end_" name))))]
    [(asks? "raw") lines]
    [(asks? "drawer") (append '(":results:") lines '(":end:"))]
    [(asks? "code") (between (string-append "#+begin_src " language) "#+end_src")]
    [(asks? "org") (between "#+begin_src org" "#+end_src")]
    [(asks? "html" "latex") (between (string-append "#+begin_export " (if (asks? "html") "html" "latex")) "#+end_export")]
    [(and (asks? "list") (or listed (not value?)))
     (append* (for/list ([i (in-list (or listed lines))]) (define l (string-split (if (pair? i) (string-join (map in-cell i) "\n") (if (string? i) i "")) "\n")) (if (null? l) '("-") (cons (string-append "- " (first l)) (map (lambda (x) (string-append "  " x)) (rest l))))))]
    [(and listed (null? listed)) '()]
    [listed (table-lines (if (pair? (first listed)) listed (list listed)))]
    [(and value? (asks? "table" "vector")) (table-lines (list (list text)))]
    [(>= (length lines) 10) (between "#+begin_example" "#+end_example")]
    [else (for/list ([l (in-list lines)]) (if (string=? l "") ": " (string-append ": " l)))]))
(define (commas lines) (for/list ([l (in-list lines)]) (regexp-replace #px"^(,*)(?=[*]|#[+])" l ",\\1")))
(define (in-cell v) (cond [(string? v) v] [(pair? v) (string-append "(" (string-join (map in-cell v) " ") ")")] [else ""]))
(define (table-lines rows)
  (define wide (apply max 1 (map length (filter pair? rows))))
  (define text
    (string-append* (for/list ([r (in-list rows)])
                      (cond [(eq? r 'rule) "|-\n"]
                            [else (string-append "|" (string-append* (for/list ([c (in-list (let ([l (if (pair? r) r (list r))]) (append l (make-list (max 0 (- wide (length l))) ""))))])
                                                                       (string-append " " (string-replace (regexp-replace* #px"\\s*\n\\s*" (in-cell c) " ") "|" "\\vert{}") " |"))) "\n")]))))
  (define changes (align-table (read-document text) 0))
  (define its (if (moved? changes) (moved-changes changes) changes))
  (string-split (if (pair? its) (apply-changes text its) text) "\n"))

;; A list as Python, Ruby and JavaScript write it, as a list of texts and such lists, where `none` between rows is a line; or #f for what is none.
(define (python-list text none)
  (define tokens (and (regexp-match? #px"^\\s*[[(]" text)
                      (regexp-match* #px"[][(),]|'(?:\\\\.|[^'\\\\])*'|\"(?:\\\\.|[^\"\\\\])*\"|`(?:\\\\.|[^`\\\\])*`|[^][(){},'\"`\\s](?:[^][(){},'\"`\n]*[^][(){},'\"`\\s])?|\\s+" text)))
  (define its (and tokens (= (string-length text) (apply + (map string-length tokens))) (filter (lambda (t) (not (regexp-match? #px"^\\s+$" t))) tokens)))
  (define (value tokens)               ; -> the value and the tokens after it, or #f
    (cond [(null? tokens) #f]
          [(member (first tokens) '("[" "(")) (items (rest tokens) '())]
          [(member (first tokens) '("]" ")" ",")) #f]
          [else (cons (plain-value (first tokens)) (rest tokens))]))
  (define (items tokens before)
    (cond [(null? tokens) #f]
          [(member (first tokens) '("]" ")")) (cons (reverse before) (rest tokens))]
          [else (define v (value tokens))
                (cond [(not v) #f]
                      [(and (pair? (cdr v)) (string=? (cadr v) ",")) (items (cddr v) (cons (car v) before))]
                      [(and (pair? (cdr v)) (member (cadr v) '("]" ")"))) (items (cdr v) (cons (car v) before))]
                      [else #f])]))
  (define v (and its (value its)))
  (and v (null? (cdr v))
       (let ([rows (car v)]) (if (and (pair? rows) (pair? (first rows))) (for/list ([r (in-list rows)]) (if (and none (equal? r none)) 'rule r)) rows))))
(define (plain-value token)
  (if (regexp-match? #px"^['\"`]" token)
      (regexp-replace* #px"\\\\(.)" (substring token 1 (sub1 (string-length token))) (lambda (_ c) (cond [(string=? c "n") "\n"] [(string=? c "t") "\t"] [else c])))
      token))

;; Where the result goes: in the place of the one that the block has, which keeps its lines `#+RESULTS:` and the like, or below the block, as far in as the block is.
(define (result-changes d n lines asked newline)
  (define s (org-text-text d))
  (define tree (org-text-tree d))      ; made anew each time, so n is looked for in this one
  (define all (elements-around tree n))
  (define after (let ([l (memf (lambda (x) (= (node-begin x) (node-begin n))) all)]) (and l (pair? (rest l)) (second l))))
  (define old (result-of s n after (elements-of tree)))
  (define (stop x) (let back ([i (node-end x)]) (if (and (> i (node-begin x)) (memv (string-ref s (sub1 i)) '(#\newline #\return #\space #\tab))) (back (sub1 i)) i)))
  (define (room place) (car (regexp-match #px"^[ \t]*" (substring s place (line-end s place (string-length s))))))
  (define (written in) (string-join (for/list ([l (in-list lines)]) (string-append (if (string=? l "") "" in) l)) newline))
  (cond
    [old
     (define head (let loop ([i (node-begin old)] [found? #f])        ; where the result itself begins
                    (define e (line-end s i (string-length s)))
                    (define l (substring s i e))
                    (cond [(and (regexp-match? #px"^[ \t]*#\\+[^ \t:]+(?:\\[[^\r\n]*\\])?:" l) (< e (stop old))) (loop (add1 e) #t)] [else i])))
     (define empty? (regexp-match? #px"^[ \t]*#\\+(?i:results)(?:\\[[^]\r\n]*\\])?:[^\r\n]*$" (substring s head (stop old))))       ; nothing is there yet
     (define in (room (node-begin old)))
     (define-values (from to) (if empty? (values (stop old) (stop old)) (values head (stop old))))
     (define its (written in))
     (cond [(null? lines) (if empty? '() (list (list (let back ([i head]) (if (and (> i 0) (memv (string-ref s (sub1 i)) '(#\newline #\return))) (back (sub1 i)) i)) to "")))]
           [empty? (list (list from to (string-append newline its)))]
           [(member "append" asked) (list (list to to (string-append newline its)))]
           [(member "prepend" asked) (list (list from from (string-append its newline)))]
           [else (list (list from to its))])]
    [else
     (define in (room (node-begin n)))
     (define name (regexp-match #px"(?mi:^[ \t]*#\\+name:[ \t]*([^\r\n]*?)[ \t]*\r?$)" (substring s (node-begin n) (node-end n))))
     (define at (stop n))
     (define more (substring s at))
     (list (list at at (string-append newline newline in "#+RESULTS:" (if (and name (not (string=? (second name) ""))) (string-append " " (second name)) "")
                                      (if (null? lines) "" (string-append newline (written in)))
                                      (cond [(string=? more "") newline] [(regexp-match? #px"^[ \t]*\r?\n(?:[ \t]*(?:\r?\n|$)|$)" more) ""] [else newline]))))]))
(define (elements-around tree n)
  (let find ([x tree])
    (define kids (node-children x))
    (if (ormap (lambda (k) (and (eq? (node-type k) 'src-block) (= (node-begin k) (node-begin n)))) kids) kids (or (for/or ([k (in-list kids)] #:when (and (<= (node-begin k) (node-begin n)) (>= (node-end k) (node-end n)))) (find k)) (list n)))))
(define (elements-of tree) (append* (for/list ([c (in-list (node-children tree))]) (cons c (elements-of c)))))
