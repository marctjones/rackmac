#lang racket/base
;; The names in the text of a Racket program, as it stands while a person writes it (rackmac #681, #683): what it defines, what it requires, what it provides, and
;; which names hold at a place. It only reads the text: nothing of the program runs, and none of its macros is expanded. So it knows the usual forms and
;; no others, and a program that is half typed has its names too.
;;
;; A definition or a (require ...) of the module is one whose parenthesis is the first character of its line. That is how such a form is found without reading all
;; the text, which is asked for after each letter.
(require racket/contract/base racket/list racket/string syntax-color/racket-lexer)
(define place/c exact-nonnegative-integer?)
(provide
 (contract-out
  [struct name-use ([name string?] [from place/c] [to place/c])]                                       ; where a name stands
  ;; header: the name, or how it is called, such as (add a b). words: the comment right above it, without its marks, or #f.
  [struct definition ([name string?] [from place/c] [to place/c] [header string?] [words (or/c #f string?)])]
  ;; module: a library, or a file as the program writes it. names: of what the module provides, given all of that -> (name here . name there).
  [struct import ([module (or/c symbol? string?)] [names (-> (listof string?) (listof (cons/c string? string?)))])]
  [definitions (-> string? (listof definition?))]
  [defined-names (-> string? (listof name-use?))]              ; only the names, which takes less long
  [imports (-> string? (listof import?))]                      ; the language first
  [provided-names (-> string? (listof string?))]
  [name-at (-> string? place/c (or/c #f name-use?))]           ; the name there or that ends there, unless that is in a string or a comment
  [names-around (-> string? place/c (listof name-use?))]))     ; what the forms round a place bind, the innermost first

(struct name-use (name from to) #:transparent)
(struct definition (name from to header words) #:transparent)
(struct import (module names) #:transparent)

;; ---- the text as a tree -----------------------------------------------------------------------------

;; An atom's kind is 'name, 'string or 'other. A group without a last parenthesis goes on to the end of what was read.
(struct atom (kind text from to) #:transparent)
(struct group (items from to) #:transparent)

;; The items in the text from one place to another.
(define (read-items text from to)
  (define in (open-input-string (string-replace (substring text from to) "\r" " ")))
  (port-count-lines! in)
  ;; open: the groups that are not ended, the innermost first, each its start and its items so far, the last first
  (let loop ([open '()] [items '()] [quoted? #f])
    (define-values (lexeme type paren start end) (racket-lexer in))
    (define (at n) (+ from (sub1 n)))
    (define (ended to) (group (reverse items) (car (first open)) to))
    (cond
      [(and (eof-object? lexeme) (null? open)) (reverse items)]
      [(eof-object? lexeme) (loop (rest open) (cons (ended to) (cdr (first open))) #f)]
      [(memq type '(white-space comment sexp-comment no-color)) (loop open items quoted?)]
      [(memq paren '(|(| |[| |{|)) (loop (cons (cons (at start) items) open) '() #f)]
      [paren (if (null? open) (loop open items #f) (loop (rest open) (cons (ended (at end)) (cdr (first open))) #f))]
      [(and (string? lexeme) (member lexeme '("'" "`" "," ",@" "#'"))) (loop open items (member lexeme '("'" "`")))]
      [else
       (define kind (cond [quoted? 'other] [(eq? type 'symbol) 'name] [(eq? type 'string) 'string] [else 'other]))
       (loop open (cons (atom kind (substring text (at start) (at end)) (at start) (at end)) items) #f)])))

;; Where the form of the module that a place is in starts and ends.
(define longest 60000)       ; characters of one that are read
(define (form-round text at)
  (define n (string-length text))
  (define (starts? i) (and (memv (string-ref text i) '(#\( #\[ #\#)) (or (zero? i) (memv (string-ref text (sub1 i)) '(#\newline #\return)))))
  (define from (let loop ([i (min at (sub1 n))]) (cond [(or (<= i 0) (<= i (- at longest))) (max 0 i)] [(starts? i) i] [else (loop (sub1 i))])))
  (define to (let loop ([i (max at (add1 from))]) (cond [(or (>= i n) (>= i (+ at longest))) (min n i)] [(starts? i) i] [else (loop (add1 i))])))
  (values from to))

(define (name? i) (and (atom? i) (eq? (atom-kind i) 'name) (not (member (atom-text i) '("." "...")))))
(define (use-of a) (name-use (atom-text a) (atom-from a) (atom-to a)))
(define (head-of g) (let ([items (if (group? g) (group-items g) '())]) (and (pair? items) (name? (first items)) (atom-text (first items)))))
(define (items-after g n) (let ([items (group-items g)]) (if (> (length items) n) (list-tail items n) '())))

(define (name-at text at)
  (define-values (from to) (form-round text at))
  (define found
    (let look ([items (if (< from to) (read-items text from to) '())])
      (for/or ([i (in-list items)])
        (cond [(group? i) (and (<= (group-from i) at (group-to i)) (look (group-items i)))]
              [else (and (<= (atom-from i) at (atom-to i)) (memq (atom-kind i) '(name other)) i)]))))
  ;; a quoted name is a value, and a number none
  (and found (name? found) (use-of found)))

;; ---- what a form binds ------------------------------------------------------------------------------

(define (starts-with? word . beginnings) (and word (for/or ([b (in-list beginnings)]) (string-prefix? word b))))

;; Of the arguments of a procedure: a name, or a list with names, [name default] and keywords.
(define (arguments item)
  (cond [(name? item) (list (use-of item))]
        [(group? item) (for/list ([i (in-list (group-items item))] #:when (or (name? i) (and (group? i) (head-of i)))) (use-of (if (group? i) (first (group-items i)) i)))]
        [else '()]))
;; Of [name value] or [(name name) value].
(define (clause-names clause) (if (and (group? clause) (pair? (group-items clause))) (arguments* (first (group-items clause))) '()))
(define (arguments* item) (if (group? item) (append-map arguments* (group-items item)) (arguments item)))
;; Of a pattern of match: what is no name of a form, such as list in (list a b).
(define (pattern-names item)
  (cond [(name? item) (if (string=? (atom-text item) "_") '() (list (use-of item)))]
        [(group? item) (append-map pattern-names (if (head-of item) (items-after item 1) (group-items item)))]
        [else '()]))

;; What a definition among the forms of a body binds there.
(define (defined-by item)
  (define head (head-of item))
  (define its (if (starts-with? head "define" "match-define" "struct") (items-after item 1) '()))
  (cond
    [(null? its) '()]
    [(string=? head "struct") (if (name? (first its)) (struct-names (first its) (rest its)) '())]
    [(string-prefix? head "match-define") (pattern-names (first its))]
    [(string-prefix? head "define-values") (arguments* (first its))]
    [else (let innermost ([i (first its)]) (cond [(name? i) (list (use-of i))] [(and (group? i) (pair? (group-items i))) (innermost (first (group-items i)))] [else '()]))]))
(define (struct-names name others)
  (define (of . parts) (name-use (string-append* parts) (atom-from name) (atom-to name)))
  (define own (atom-text name))
  (define mutable? (for/or ([o (in-list others)]) (and (atom? o) (string=? (atom-text o) "#:mutable"))))
  (define fields (for/first ([o (in-list others)] #:when (group? o)) o))
  (append (list (of own) (of own "?"))
          (append* (for/list ([f (in-list (if fields (arguments fields) '()))])
                     (define field (name-use-name f))
                     (cons (of own "-" field) (if mutable? (list (of "set-" own "-" field "!")) '()))))))

;; What a form binds for what is in it. above: the form that it stands in, and the one round that, or #f.
(define (bound-in g above)
  (define head (head-of g))
  (define its (items-after g 1))
  (define (lists n) (append-map (lambda (l) (append-map clause-names (group-items l))) (filter group? (take its (min n (length its))))))
  (append
   (append-map defined-by (group-items g))
   (cond
     [(null? its) (if (group? (safe-first (group-items g))) (clause-binds g above) '())]
     [(starts-with? head "lambda" "\u03BB") (arguments (first its))]
     [(starts-with? head "define-values" "define-syntax-rule") '()]
     [(starts-with? head "define") (let deeper ([i (first its)]) (if (group? i) (append (arguments (group (items-after i 1) 0 0)) (let ([inner (safe-first (group-items i))]) (if inner (deeper inner) '()))) '()))]
     [(starts-with? head "let/") (arguments (first its))]
     [(starts-with? head "let") (if (name? (first its)) (cons (use-of (first its)) (lists 2)) (lists 1))]
     [(starts-with? head "for/fold" "for*/fold" "for/foldr" "for*/foldr") (lists 2)]
     [(starts-with? head "for/lists" "for*/lists") (append (arguments (first its)) (lists 2))]
     [(or (member head '("for" "for*" "do")) (starts-with? head "for/" "for*/")) (lists 1)]
     [else (clause-binds g above)])))
(define (safe-first l) (and (pair? l) (first l)))
(define (safe-last l) (and (pair? l) (last l)))
;; A clause, such as [(list a b) (+ a b)] of match.
(define (clause-binds g above)
  (define head (and above (head-of above)))
  (define its (group-items g))
  (cond [(null? its) '()]
        [(member head '("match" "match-lambda" "match*")) (pattern-names (first its))]
        [(member head '("case-lambda")) (arguments (first its))]
        [else '()]))

(define (names-around text at)
  (define-values (from to) (form-round text at))
  (let look ([items (if (< from to) (read-items text from to) '())] [above #f] [found '()])
    (define round (findf (lambda (i) (and (group? i) (< (group-from i) at) (<= at (group-to i)))) items))
    (if round
        (look (group-items round) round (append (bound-in round above) found))
        (remove-duplicates found string=? #:key name-use-name))))

;; ---- the module -------------------------------------------------------------------------------------

(define (form-at text from) (safe-first (let-values ([(from to) (form-round text from)]) (read-items text from to))))

(define definition-start #px"(?m:^)\\((?:define[^\\s()\\[\\]]*|match-define[^\\s()\\[\\]]*|struct)(?=[\\s(\\[])")
;; (list use start after-head) for each name that is defined: where its form starts, and where what follows its first word does.
(define (defined text)
  (append*
   (for/list ([m (in-list (regexp-match-positions* definition-start text))])
     ;; Most forms have their name next, and then the form need not be read. A match in a string takes as long as what it may look at is, so it is given an end.
     (define simple (regexp-match-positions #px"^[ \t]+(\\(*)([^\\s()\\[\\]{}\"',`;]+)" text (cdr m) (min (string-length text) (+ (cdr m) 200))))
     (define head (substring text (add1 (car m)) (cdr m)))
     (define names
       (if (and simple (not (string=? head "struct")) (not (regexp-match? #rx"values|match" head)))
           (list (name-use (substring text (car (third simple)) (cdr (third simple))) (car (third simple)) (cdr (third simple))))
           (let ([form (form-at text (car m))]) (if (group? form) (defined-by form) '()))))
     (map (lambda (n) (list n (car m) (cdr m))) names))))
(define (defined-names text) (map first (defined text)))
(define (definitions text)
  (for/list ([d (in-list (remove-duplicates (defined text) string=? #:key (lambda (d) (name-use-name (first d)))))])
    (define use (first d))
    (definition (name-use-name use) (name-use-from use) (name-use-to use) (header-at text (third d) use) (words-above text (second d)))))
;; (add a b), from its first parenthesis to the one that ends it, on one line.
(define (header-at text from use)
  (define at (or (for/first ([i (in-range from (name-use-from use))] #:unless (char-whitespace? (string-ref text i))) i) from))
  (cond [(and (< at (string-length text)) (char=? (string-ref text at) #\() (<= at (name-use-from use)))
         (define form (safe-first (read-items text at (min (string-length text) (+ at 2000)))))
         (if (group? form) (string-normalize-spaces (substring text at (group-to form))) (name-use-name use))]
        [else (name-use-name use)]))
(define (words-above text at)
  (let loop ([end (sub1 at)] [lines '()])
    (define start (and (> end 0) (let back ([i end]) (if (or (zero? i) (char=? (string-ref text (sub1 i)) #\newline)) i (back (sub1 i))))))
    (define line (and start (regexp-match #px"^;+[ \t]?(.*?)\\s*$" (substring text start end))))
    (cond [line (loop (sub1 start) (cons (second line) lines))]
          [(null? lines) #f]
          [else (string-join lines "\n")])))

;; start: a pattern for how such a form starts
(define (forms-at text start)
  (for*/list ([m (in-list (regexp-match-positions* start text))] [form (in-value (form-at text (car m)))] #:when (group? form)) form))

(define (same names) (for/list ([n (in-list names)]) (cons n n)))
(define (imports text)
  (define language (regexp-match #px"^(?:#![^\n]*\n|\\s|;[^\n]*\n)*#lang[ \t]+(?:at-exp[ \t]+)?([^\\s]+)" text 0 (min (string-length text) 5000)))
  (append
   (if language (list (import (string->symbol (second language)) same)) '())
   (append* (for/list ([form (in-list (forms-at text #px"(?m:^)[(]require(?=[\\s(\\[\"])"))]) (append-map imports-of (items-after form 1))))))
(define (imports-of spec)
  (define head (head-of spec))
  (define its (if (group? spec) (items-after spec 1) '()))
  ;; those of the spec inside, with their names changed. change: what it gives -> what this gives
  (define (inner change) (for/list ([i (in-list (if (pair? its) (imports-of (first its)) '()))]) (import (import-module i) (lambda (all) (change ((import-names i) all))))))
  (define (pairs) (for/list ([i (in-list (if (pair? its) (rest its) '()))]) (define names (map atom-text (filter name? (if (group? i) (group-items i) (list i))))) (if (null? names) (cons "" "") (cons (first names) (last names)))))
  (cond
    [(name? spec) (list (import (string->symbol (atom-text spec)) same))]
    [(atom? spec) (if (and (eq? (atom-kind spec) 'string) (regexp-match? #px"^\"[^\"]+\"$" (atom-text spec))) (list (import (substring (atom-text spec) 1 (sub1 (string-length (atom-text spec)))) same)) '())]
    [(not head) '()]
    [(string=? head "only-in") (define only (pairs)) (inner (lambda (all) (for*/list ([p (in-list only)] [a (in-value (assoc (car p) all))] #:when a) (cons (cdr p) (cdr a)))))]
    [(string=? head "except-in") (define not-these (map car (pairs))) (inner (lambda (all) (filter (lambda (a) (not (member (car a) not-these))) all)))]
    [(string=? head "rename-in") (define others (pairs)) (inner (lambda (all) (for/list ([a (in-list all)]) (cons (let ([p (assoc (car a) others)]) (if p (cdr p) (car a))) (cdr a)))))]
    [(string=? head "prefix-in")
     (define prefix (and (pair? its) (name? (first its)) (atom-text (first its))))
     (for/list ([i (in-list (if (and prefix (pair? (rest its))) (imports-of (second its)) '()))])
       (import (import-module i) (lambda (all) (for/list ([a (in-list ((import-names i) all))]) (cons (string-append prefix (car a)) (cdr a))))))]
    [(member head '("for-syntax" "combine-in")) (append-map imports-of its)]
    [else '()]))

(define (provided-names text)
  (define own (map name-use-name (defined-names text)))
  (define (of-struct name) (filter (lambda (n) (or (string=? n name) (string=? n (string-append name "?")) (string-prefix? n (string-append name "-")))) own))
  (define (names-of item)
    (define its (if (group? item) (items-after item 1) '()))
    (define head (head-of item))
    (cond
      [(name? item) (list (atom-text item))]
      [(not head) '()]
      [(string=? head "all-defined-out") own]
      [(string=? head "struct-out") (if (pair? its) (append-map of-struct (map name-use-name (arguments (first its)))) '())]
      [(string=? head "rename-out") (for*/list ([i (in-list its)] #:when (group? i) [new (in-value (safe-last (group-items i)))] #:when (name? new)) (atom-text new))]
      [(string=? head "except-out") (remove* (append-map names-of (if (pair? its) (rest its) '())) (if (pair? its) (names-of (first its)) '()))]
      [(string=? head "protect-out") (append-map names-of its)]
      [(string=? head "contract-out")
       (append* (for/list ([i (in-list its)] #:when (and (group? i) (head-of i)))
                  (define parts (group-items i))
                  (cond [(and (string=? (head-of i) "struct") (> (length parts) 2))
                         (define name (let ([n (second parts)]) (if (group? n) (safe-first (group-items n)) n)))
                         (if (and name (name? name)) (map name-use-name (struct-names name (cddr parts))) '())]
                        [(and (string=? (head-of i) "rename") (> (length parts) 2) (name? (third parts))) (list (atom-text (third parts)))]
                        [else (list (head-of i))])))]
      [else '()]))
  (remove-duplicates (append* (for/list ([form (in-list (forms-at text #px"(?m:^)[(]provide(?=[\\s(\\[\"])"))]) (append-map names-of (items-after form 1))))))
