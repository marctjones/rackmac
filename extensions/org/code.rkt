#lang rackmac/part
;; The blocks of code of an Org file: what is in one, what its header says, and where its result stands. Nothing here runs anything. It knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt")
(provide block-lines block-words headers-of result-of references-of reference-rx)

;; The lines between `#+begin_` and `#+end_` of a block, from s: without what they are indented by together, and without the comma that Org puts before a line that would read as its own.
(define (block-lines s n)
  (define all (string-split (substring s (node-begin n) (node-end n)) #px"\r?\n" #:trim? #f))
  (define from (memf (lambda (l) (regexp-match? #px"^[ \t]*#\\+(?i:begin)_" l)) all))
  (define ends (reverse (if from (rest from) '())))
  (define last-one (memf (lambda (l) (regexp-match? #px"^[ \t]*#\\+(?i:end)_" l)) ends))
  (unindented (for/list ([l (in-list (reverse (if last-one (rest last-one) '())))]) (regexp-replace #px"^([ \t]*),(,*(?:[*]|#[+]))" l "\\1\\2"))))
(define (block-words s n) (string-join (block-lines s n) "\n"))
(define (unindented lines)             ; a tab stays one where nothing is taken from it: a Makefile needs it
  (define full (filter (lambda (l) (not (string=? "" (string-trim l)))) lines))
  (define least (if (null? full) 0 (apply min (map (lambda (l) (string-length (spaces-of l))) full))))
  (for/list ([l (in-list lines)]) (cond [(string=? "" (string-trim l)) ""] [else (without-columns l least)])))
(define (without-columns l columns)
  (let loop ([i 0] [at 0])
    (cond [(>= at columns) (string-append (make-string (- at columns) #\space) (substring l i))]
          [else (loop (add1 i) (if (char=? (string-ref l i) #\tab) (* 8 (add1 (quotient at 8))) (add1 at)))])))
(define (spaces-of l)                  ; a tab goes to the next eighth place
  (make-string (for/fold ([n 0]) ([ch (in-string (car (regexp-match #px"^[ \t]*" l)))]) (if (char=? ch #\tab) (* 8 (add1 (quotient n 8))) (add1 n))) #\space))

;; What the header of a block says, from the least to the most special place: the file, the headings above it, the lines `#+HEADER:`, and the block's own first line.
;; -> a procedure from a block to a hash of name -> words
(define (headers-of s tree)
  (define file                         ; name of the property, without a + -> what it says
    (for/fold ([all (hash)]) ([m (in-list (regexp-match* #px"(?mi:^[ \t]*#\\+property:[ \t]*(header-args\\S*)[ \t]+([^\r\n]*))" s #:match-select rest))]) (with-property all m)))
  (lambda (n) (header-of s tree file n)))
;; A property says all there is, in place of the ones before, and with a + after its name it adds to them.
(define (with-property all p)
  (define key (string-downcase (first p)))
  (define name (regexp-replace #px"[+]$" key ""))
  (hash-set all name (said (if (string=? key name) (hash) (hash-ref all name (hash))) (second p))))
(define (header-of s tree file n)
  (define language (string-downcase (or (and (pair? (node-facts n)) (car (node-facts n))) "")))
  (define (around h)                   ; h, and the headings in it that n is under
    (define next (findf (lambda (c) (and (eq? (node-type c) 'headline) (<= (node-begin c) (node-begin n)) (< (node-begin n) (node-end c)))) (node-children h)))
    (cons h (if next (around next) '())))
  (define above
    (for*/list ([h (in-list (around tree))] [c (in-list (own-elements h))] #:when (eq? (node-type c) 'property-drawer)
                [p (in-list (node-children c))] #:when (and (eq? (node-type p) 'node-property) (regexp-match? #px"^(?i:header-args)" (first (node-facts p)))))
      (node-facts p)))
  (define properties (for/fold ([all file]) ([p (in-list above)]) (with-property all p)))
  (define own (string-split (substring s (node-begin n) (node-end n)) #px"\r?\n" #:trim? #f))
  (define-values (before from) (splitf-at own (lambda (l) (not (regexp-match? #px"^[ \t]*#\\+(?i:begin_src)" l)))))
  (define of-properties
    (for*/fold ([all (hash)]) ([key (in-list (list "header-args" (string-append "header-args:" language)))] [(name words) (in-hash (hash-ref properties key (hash)))]) (hash-set all name words)))
  (for/fold ([all of-properties])
            ([w (in-list (append (for*/list ([l (in-list before)] [m (in-value (regexp-match #px"^[ \t]*#\\+(?i:headers?):(.*)$" l))] #:when m) (second m))
                                 (if (pair? from) (list (regexp-replace #px"^[ \t]*#\\+(?i:begin_src)[ \t]*[^ \t]*" (first from) "")) '())))])
    (said all w)))
(define (said all words)
  (for/fold ([all all]) ([m (in-list (regexp-match* #px"(?:^|[ \t])(:[A-Za-z][^ \t]*)((?:[ \t]+(?!:[A-Za-z])[^ \t]+)*)" words #:match-select rest))])
    (hash-set all (string-downcase (first m)) (string-trim (second m)))))
(define (own-elements h) (append* (for/list ([c (in-list (node-children h))]) (if (eq? (node-type c) 'section) (node-children c) '()))))

;; The result of a block among all elements of its file, in their order: the next one, when it is a result without a name, or the one that has the block's name. -> node or #f
(define (result-of s n next all)
  (define name (named s n))
  (define (results n) (regexp-match #px"^(?:[ \t]*#\\+[^\r\n]*\r?\n)*?[ \t]*#\\+(?i:results)(?:\\[[^]\r\n]*\\])?:[ \t]*([^\r\n]*?)[ \t]*(?:\r?\n|$)" (substring s (node-begin n) (node-end n))))
  (define at (and next (results next)))
  (cond [(and at (or (string=? (second at) "") (equal? (second at) name))) next]
        [name (for/first ([x (in-list all)] #:when (let ([m (results x)]) (and m (string=? (second m) name)))) x)]
        [else #f]))
(define (named s n)
  (define m (regexp-match #px"^(?:[ \t]*#\\+(?!(?i:begin|name))[^\r\n]*\r?\n)*[ \t]*#\\+(?i:name):[ \t]*([^\r\n]*?)[ \t]*\r?\n" (substring s (node-begin n) (node-end n))))
  (and m (not (string=? (second m) "")) (second m)))

;; What stands for `<<name>>` in a block whose header says :noweb: the code of the block with that name, or of all whose header says `:noweb-ref name`.
;; -> a procedure of the lines of a block, the block, and what they are for, 'run, 'write or 'export, which gives the lines and the names that nothing has
(define reference-rx #px"<<([^ \t\n](?:[^\n]*?[^ \t\n])?)>>")
(define (references-of s blocks header)
  (define-values (by-name by-reference)
    (for/fold ([names (hash)] [references (hash)]) ([n (in-list (reverse blocks))])
      (define name (named s n))
      (define reference (hash-ref (header n) ":noweb-ref" ""))
      (values (if name (hash-set names name (list n)) names) (if (string=? reference "") references (hash-update references reference (lambda (l) (cons n l)) '())))))
  (define (way n for)
    (define asked (string-split (string-downcase (hash-ref (header n) ":noweb" "no"))))
    (define (asks? . words) (ormap (lambda (w) (member w asked)) words))
    (cond [(asks? "yes") 'put]
          [else (case for
                  [(run) (if (asks? "eval" "no-export" "strip-export" "strip-tangle") 'put 'keep)]
                  [(write) (cond [(asks? "tangle" "no-export" "strip-export") 'put] [(asks? "strip-tangle") 'drop] [else 'keep])]
                  [else (cond [(asks? "strip-tangle") 'put] [(asks? "strip-export") 'drop] [else 'keep])])]))
  (define unknown '())
  (define room 100000)                 ; lines: a few blocks that name each other often could ask for more than any computer holds
  (define (unknown! name) (set! unknown (cons name unknown)) '())
  (define (code-of name for around)
    (define its (or (hash-ref by-name name #f) (hash-ref by-reference name #f)))
    (cond [(or (not its) (member name around)) (unknown! name)]
          [else (append* (for/list ([n (in-list its)]) (define own (filled (block-lines s n) n for (cons name around)))
                           (define between (string-trim (hash-ref (header n) ":noweb-sep" "") "\""))
                           (if (string=? between "") own (append own (list between)))))]))
  (define (filled lines n for around)
    (define its (way n for))
    (define prefix? (not (string-ci=? (hash-ref (header n) ":noweb-prefix" "yes") "no")))
    (if (eq? its 'keep) lines
        (append* (for/list ([l (in-list lines)])
                   (define all (regexp-match-positions* reference-rx l #:match-select values))
                   (if (null? all) (list l) (line-filled l all (eq? its 'put) prefix? for around))))))
  (define (line-filled l all put? prefix? for around)
    (define-values (lines at)          ; the last line first
      (for/fold ([lines '("")] [at 0]) ([m (in-list all)])
        (define before (substring l at (car (first m))))
        (define code (if put? (code-of (substring l (car (second m)) (cdr (second m))) for around) '()))
        (set! room (- room (length code)))
        (when (negative? room) (error "The blocks that name each other with << >> would give too much code."))
        (define start (string-append (first lines) before))
        (values (cond [(null? code) (cons start (rest lines))]
                      [else (append (reverse (for/list ([c (in-list (rest code))]) (if prefix? (string-append before c) c))) (cons (string-append start (first code)) (rest lines)))])
                (cdr (first m)))))
    (reverse (cons (string-append (first lines) (substring l at)) (rest lines))))
  (lambda (lines n for)
    (set! unknown '())
    (let ([its (filled lines n for '())]) (values its (remove-duplicates (reverse unknown))))))
