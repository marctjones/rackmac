#lang rackmac/part
;; The formulas under a table: working them out, and keeping them right when a row or a column comes or goes. As in edits.rkt; a text in place of changes says why it cannot be done.
(require racket/list racket/string "parser.rkt" "edits.rkt" "dates.rkt" "numbers.rkt" "calculate.rkt")
(provide formula-lines table-worked-out renumbered set-formula (struct-out worked-out))

(define formula-line-rx #px"^([ \t]*#\\+[Tt][Bb][Ll][Ff][Mm]:[ \t]*)([^\r\n]*)")
;; The lines of formulas of a table: (list from text) each, with the place of the text.
(define (formula-lines s table)
  (let loop ([i (node-inside-end table)])
    (define m (and (< i (node-end table)) (regexp-match formula-line-rx s i)))
    (if m (cons (list (+ i (string-length (second m))) (third m)) (loop (min (string-length s) (add1 (line-end s i (string-length s)))))) '())))
(define (formulas-in text) (filter (lambda (f) (not (string=? f ""))) (map string-trim (string-split text "::"))))

;; ------------------------------------------------------------------------------------------------ working them out

;; rows: the table's, as rows-of in tables.rkt gives them. problems: why cells say #ERROR, each once.
(struct worked-out (rows problems))
;; A table as it is reckoned with. cells: (row . column) -> text, from 1. rules: for each line drawn across, how many rows are above it. names: what $name stands for, an expression, a column's place or a value.
(struct grid (cells rows columns rules names))

(define markers '("" "!" "^" "_" "$" "#" "*" "/"))
(define (grid-of rows more)
  (define data (filter pair? rows))
  (define columns (apply max 1 (map length data)))
  (define cells (for*/hash ([(r i) (in-indexed data)] [(c k) (in-indexed r)]) (values (cons (add1 i) (add1 k)) c)))
  (define-values (rules _n) (for/fold ([rules '()] [n 0]) ([r (in-list rows)]) (if (pair? r) (values rules (add1 n)) (values (cons n rules) n))))
  (define own
    (for*/fold ([names (hash)]) ([(r i) (in-indexed data)] [(c k) (in-indexed r)] #:when (and (positive? k) (member (first r) '("!" "^" "_" "$"))))
      (define name? (regexp-match? #px"^[A-Za-z][A-Za-z0-9_]*$" c))
      (define given (regexp-match #px"^([A-Za-z][A-Za-z0-9_]*)=(.*)$" c))
      (case (first r)
        [("!") (if name? (hash-set names c (list 'column (add1 k))) names)]
        [("^") (if name? (hash-set names c (list 'cell i (add1 k))) names)]
        [("_") (if name? (hash-set names c (list 'cell (+ i 2) (add1 k))) names)]
        [else (if given (hash-set names (second given) (list 'words (third given))) names)])))
  (grid cells (length data) columns (reverse rules) (lambda (name) (or (hash-ref own name #f) (more name)))))

(define (cell g r c) (hash-ref (grid-cells g) (cons r c) ""))
;; Where a row or a column is, seen from `here`. end: 'from or 'to in a range, or #f. A line drawn across stands for the row below it, or above it at the end of a range.
(define (row-at g row here end)
  (define last (grid-rows g))
  (define r
    (cond
      [(not row) here]
      [else
       (define-values (base offset) (values (first row) (second row)))
       (case base
         [(here) (+ here offset)] [(top) offset] [(bottom) (+ last offset)]
         [else
          (define rules (grid-rules g))
          (define which (second base))
          (define rule
            (cond [(number? which) (cond [(<= which (length rules)) (list-ref rules (sub1 which))] [(and (eq? end 'to) (= which (add1 (length rules)))) last] [else (raise (refused (format "The table has no line drawn across for ~a." (make-string which #\I))))])]
                  [(eq? (first which) 'before) (define above (reverse (filter (lambda (n) (< n here)) rules))) (if (> (second which) (length above)) 0 (list-ref above (sub1 (second which))))]
                  [else (define below (filter (lambda (n) (>= n here)) rules)) (if (> (second which) (length below)) last (list-ref below (sub1 (second which))))]))
          (cond [(positive? offset) (+ rule offset)] [(negative? offset) (+ rule offset 1)] [(eq? end 'to) rule] [else (add1 rule)])])]))
  (if (<= 1 r last) r (raise (refused (if row (format "A formula asks for row ~a, and the table has ~a." r last) "The table has no such row.")))))
(define (column-at g column here)
  (define c
    (cond [(not column) here]
          [(string? column) (define its ((grid-names g) column)) (if (and (pair? its) (eq? (first its) 'column)) (second its) (raise (refused (format "The table has no column \u201C~a\u201D." column))))]
          [else (case (first column) [(here) (+ here (second column))] [(top) (second column)] [else (+ (grid-columns g) (second column))])]))
  (if (<= 1 c (grid-columns g)) c (raise (refused (format "A formula asks for column ~a, and the table has ~a." c (grid-columns g))))))

(define ((looker g m r c remote now) what)
  (define (value-at r c) (cell-value (cell g r c) m #t))
  (cond
    [(equal? what '(now)) (text->day (string-append "<" now ">"))]
    [(and (pair? what) (eq? (first what) 'words)) (define v (words-at g (second what) r c)) (and v (string=? (string-trim v) "") "")]
    [(pair? what) ((looker (remote (second what)) m r c remote now) (third what))]
    [(span? what)
     (define-values (from to) (values (span-from what) (span-to what)))
     (define-values (r1 r2) (values (row-at g (ref-row from) r 'from) (row-at g (ref-row to) r 'to)))
     (define-values (c1 c2) (values (column-at g (ref-column from) c) (column-at g (or (ref-column to) (ref-column from)) c)))
     (for*/list ([i (in-inclusive-range (min r1 r2) (max r1 r2))] [k (in-inclusive-range (min c1 c2) (max c1 c2))]) (cell-value (cell g i k) m #f))]
    [(and (string? (ref-column what)) (not (ref-row what)))
     (define its ((grid-names g) (ref-column what)))
     (case (and its (first its))
       [(column) (value-at r (second its))]
       [(cell) (value-at (second its) (third its))]
       [(words) (cell-value (second its) m #t)]
       [else (raise (refused (format "Nothing in this file says what \u201C$~a\u201D is." (ref-column what))))])]
    [else (value-at (row-at g (ref-row what) r #f) (column-at g (ref-column what) c))]))
(define (words-at g what r c) (and (ref? what) (not (string? (ref-column what))) (cell g (row-at g (ref-row what) r #f) (column-at g (ref-column what) c))))

;; A formula: which cells it is for, what is reckoned, and how it is shown. target: (list 'column c), (list 'row r) or (list 'cells r1 c1 r2 c2). source: a procedure from a row and a column to an expression.
(struct formula (target expression modes text))
(define (read-formula g text)
  (define m (or (regexp-match #px"^([@$][^=]*?)[ \t]*=(.*)$" text) (raise (refused (format "\u201C~a\u201D is no formula that Rackmac can read." text)))))
  (define-values (left right) (values (second m) (string-trim (third m))))
  (when (regexp-match? #rx"^'" right) (raise (refused (format "\u201C~a\u201D is written in Emacs Lisp, which Rackmac does not run. Nothing was changed." text))))
  (define at (last-semicolon right))
  (formula (target-of g left text) (if at (substring right 0 at) right) (read-modes (if at (substring right (add1 at)) "") text) text))
(define (last-semicolon s) (for/last ([c (in-string s)] [i (in-naturals)] #:when (char=? c #\;)) i))
(define (target-of g left text)
  (define e (read-expression left))
  (define (single x) (list (row-at g (ref-row x) 1 #f) (column-at g (ref-column x) 1)))
  (cond [(span? e) (define-values (a b) (values (single (span-from e)) (single (ref (ref-row (span-to e)) (or (ref-column (span-to e)) (ref-column (span-from e))))))) (cons 'cells (append a b))]
        [(not (ref? e)) (raise (refused (format "\u201C~a\u201D is no formula that Rackmac can read." text)))]
        [(ref-row e) (if (ref-column e) (append (list 'cells) (single e) (single e)) (list 'row (first (single e))))]
        [(and (string? (ref-column e)) ((grid-names g) (ref-column e))) => (lambda (its) (if (eq? (first its) 'cell) (list 'cells (second its) (third its) (second its) (third its)) (list 'column (column-at g (ref-column e) 1))))]
        [else (list 'column (column-at g (ref-column e) 1))]))
(define (read-modes s text)
  (define pattern (regexp-match #px"%.*$|^[^%]*%.*$" s))
  (cond
    [pattern (define flags (regexp-match #px"^([ENTUt]*)[ \t]*([^%]*%.*)$" (string-trim s)))
             (define all (string->list (second flags)))
             (modes (and (memv #\E all) #t) (and (memv #\N all) #t) (time-in all) 12 #f (third flags))]
    [else
     (define-values (digits show left)
       (let loop ([s s] [digits 12] [show #f] [left '()])
         (cond [(regexp-match #px"^p(\\d{1,3})(.*)$" s) => (lambda (m) (loop (third m) (max 1 (string->number (second m))) show left))]
               [(regexp-match #px"^([nfse])(-?\\d{1,2})(.*)$" s) => (lambda (m) (loop (fourth m) digits (list (second m) (string->number (third m))) left))]
               [(string=? s "") (values digits show left)]
               [else (loop (substring s 1) digits show (cons (string-ref s 0) left))])))
     (define strange (findf (lambda (c) (not (or (memv c '(#\E #\N #\T #\U #\t #\D)) (char-whitespace? c)))) left))
     (when strange (raise (refused (format "Rackmac does not know what \u201C~a\u201D means at the end of \u201C~a\u201D." strange text))))
     (modes (and (memv #\E left) #t) (and (memv #\N left) #t) (time-in left) digits show #f)]))
(define (time-in flags) (cond [(memv #\T flags) "T"] [(memv #\U flags) "U"] [(memv #\t flags) "t"] [else #f]))

;; @# and $# are numbers before anything is read, so that @@#$2 is the row of the same number.
(define (expression-for f r c)
  (define s (formula-expression f))
  (if (regexp-match? #rx"[@$]#" s) (read-expression (string-replace (string-replace s "@#" (number->string r)) "$#" (number->string c))) (read-expression s)))

;; The rows that a column's formula is for: those below the first line drawn across, or all; in a table with marks in its first column those marked # or *.
(define (own-rows g)
  (define first-cells (for/list ([r (in-inclusive-range 1 (grid-rows g))]) (cell g r 1)))
  (define marked? (and (andmap (lambda (t) (member t markers)) first-cells) (ormap (lambda (t) (not (string=? t ""))) first-cells)))
  (define head (or (findf positive? (grid-rules g)) 0))
  (for/list ([r (in-inclusive-range 1 (grid-rows g))] [t (in-list first-cells)] #:when (if marked? (member t '("#" "*")) (or (> r head) (= head (grid-rows g))))) r))

;; rows: with one formula's line. more: name -> what it is outside the table, or #f. remote: name -> the rows of that table, or #f. now: "2027-01-08 14:05". -> worked-out, or a text that says why not
(define (table-worked-out rows text more remote now)
  (with-handlers ([refused? refused-words])
    (define g (grid-of rows more))
    (define remote-grids (make-hash))
    (define (remote-grid name)
      (hash-ref! remote-grids name (lambda () (let ([its (remote name)]) (if its (grid-of its more) (raise (refused (format "There is no table called \u201C~a\u201D in this file." name))))))))
    (define all (map (lambda (t) (read-formula g t)) (formulas-in text)))
    (define rows-for-columns (own-rows g))
    (define (cells-of f)
      (define t (formula-target f))
      (case (first t)
        [(column) (for/list ([r (in-list rows-for-columns)]) (cons r (second t)))]
        [(row) (for/list ([c (in-inclusive-range 1 (grid-columns g))]) (cons (second t) c))]
        [else (define-values (r1 c1 r2 c2) (apply values (rest t)))
              (for*/list ([r (in-inclusive-range (min r1 r2) (max r1 r2))] [c (in-inclusive-range (min c1 c2) (max c1 c2))]) (cons r c))]))
    ;; A cell has one formula: its own, else that of its row, else that of its column.
    (define (rank f) (case (first (formula-target f)) [(column) 0] [(row) 1] [else 2]))
    (define of-cell (for*/fold ([h (hash)]) ([f (in-list (sort all < #:key rank))] [at (in-list (cells-of f))]) (hash-set h at f)))
    (define order (for*/list ([wanted (in-range 3)] [f (in-list all)] #:when (= (rank f) wanted) [at (in-list (cells-of f))] #:when (eq? (hash-ref of-cell at) f)) at))
    (define expressions (make-hash))
    (define (expression f r c) (hash-ref! expressions (if (regexp-match? #rx"[@$]#" (formula-expression f)) (list f r c) f) (lambda () (expression-for f r c))))
    ;; Once through. -> the grid and what went wrong
    (define (pass g)
      (for/fold ([g g] [wrong '()]) ([at (in-list order)])
        (define f (hash-ref of-cell at))
        (define m (formula-modes f))
        (define-values (words problem)
          (with-handlers ([no-value? (lambda (e) (values "#ERROR" (format "\u201C~a\u201D: ~a." (formula-text f) (no-value-words e))))])
            (values (as-cell (value->text (expression-value (expression f (car at) (cdr at)) m (looker g m (car at) (cdr at) remote-grid now)) m)) #f)))
        (values (grid (hash-set (grid-cells g) at words) (grid-rows g) (grid-columns g) (grid-rules g) (grid-names g)) (if problem (cons problem wrong) wrong))))
    ;; Again until nothing changes, since a formula can use what another one gives. When it never ends, once through is what counts.
    (define-values (once wrong) (pass g))
    (define-values (last-one its-wrong)
      (let loop ([g once] [wrong wrong] [left 10])
        (define-values (next now) (pass g))
        (cond [(equal? (grid-cells next) (grid-cells g)) (values g now)] [(zero? left) (values #f #f)] [else (loop next now (sub1 left))])))
    (define end (or last-one once))
    (define-values (made _n)
      (for/fold ([made '()] [n 1]) ([r (in-list rows)])
        (if (pair? r) (values (cons (for/list ([c (in-list (padded r (grid-columns g)))] [k (in-naturals 1)]) (cell end n k)) made) (add1 n)) (values (cons r made) n))))
    (define problems (remove-duplicates (reverse (or its-wrong wrong))))
    (define first-ones (filter (lambda (p) (not (string-contains? p "\u201C#ERROR\u201D"))) problems))     ; the others only follow from them
    (worked-out (reverse made) (if (null? first-ones) problems first-ones))))
(define (padded r n) (append r (make-list (- n (length r)) "")))
(define (as-cell s) (string-replace (string-trim (regexp-replace* #px"\\s+" s " ")) "|" "\\vert{}"))

;; ------------------------------------------------------------------------------------------------ when rows and columns change

;; text: formulas, one line. row, column: from the number that one had to the one it has, or #f when it is gone. -> the text, or (refused words) when a formula uses what goes.
;; An area that loses its first or last row or column is that much smaller. What a line drawn across, < or > and a sign say stays right by itself.
;; areas?: #f when rows or columns only change places, for then an area stays where it is.
(define number-ref "(?:@(\\d+))?(?:\\$(\\d+))?")
(define part-rx #px"remote[ \t]*[(][^)]*[)]|\"[^\"]*\"|(?:@(?:[-+]?\\d+|[-+]?I+(?:[-+]\\d+)?|<+|>+|#)(?:\\$(?:[-+]?\\d+|<+|>+|#|[A-Za-z_][A-Za-z0-9_]*))?|\\$(?:[-+]?\\d+|<+|>+|#|[A-Za-z_][A-Za-z0-9_]*))(?:[.][.](?:@?(?:[-+]?\\d+|[-+]?I+(?:[-+]\\d+)?|<+|>+))?(?:\\$(?:[-+]?\\d+|<+|>+))?)?")
(define (renumbered text row column [areas? #t])
  (define (new-number n to) (if (zero? n) 0 (to n)))
  (define (each-part s of) (string-append* (for/list ([p (in-list (regexp-match* part-rx s #:gap-select? #t #:match-select values))]) (if (pair? p) (of (car p)) p))))
  (define (one s gone)                 ; a ref by itself
    (regexp-replace* #px"(@|\\$)(\\d+)" s (lambda (_all sign n) (define its (new-number (string->number n) (if (string=? sign "@") row column))) (if its (string-append sign (number->string its)) (gone)))))
  (define (area s gone)                ; the ends of a range
    (define ends (string-split s ".." #:trim? #f))
    (define (nearest n to step) (or (new-number n to) (let loop ([k (+ n step)]) (cond [(<= k 0) #f] [(> k (+ n 1000)) #f] [(to k)] [else (loop (+ k step))]))))
    (define (end s step) (regexp-replace* #px"(@|\\$|^)(\\d+)" s (lambda (_all sign n) (define its (nearest (string->number n) (if (string=? sign "$") column row) step)) (if its (string-append sign (number->string its)) (gone)))))
    (define joined (string-append (end (first ends) 1) ".." (end (second ends) -1)))
    (define rows (regexp-match #px"^@(\\d+)(?:\\$\\d+)?[.][.]@(\\d+)" joined))
    (define columns (regexp-match #px"^(?:@[^$.]*)?\\$(\\d+)[.][.](?:@[^$.]*)?\\$(\\d+)" joined))
    (define was-rows (regexp-match #px"^@(\\d+)(?:\\$\\d+)?[.][.]@(\\d+)" s))
    (define was-columns (regexp-match #px"^(?:@[^$.]*)?\\$(\\d+)[.][.](?:@[^$.]*)?\\$(\\d+)" s))
    (define (turned? was now) (and was now (<= (string->number (second was)) (string->number (third was))) (> (string->number (second now)) (string->number (third now)))))
    (if (or (turned? was-rows rows) (turned? was-columns columns)) (gone) joined))
  (define (right s f)
    (define at (last-semicolon s))
    (string-append
     (each-part (if at (substring s 0 at) s)
                (lambda (p)
                  (define (gone) (raise (refused (format "The formula \u201C~a\u201D uses this. Change it first." f))))
                  (cond [(regexp-match? #rx"^remote" p) p]
                        [(regexp-match? #rx"^\"" p) (one p gone)]
                        [(regexp-match? #rx"[.][.]" p) (if areas? (area p gone) p)]
                        [else (one p gone)])))
     (if at (substring s at) "")))
  (with-handlers ([refused? refused-words])
    (define kept
      (for*/list ([part (in-list (string-split text "::"))] [f (in-value (string-trim part))] #:unless (string=? f "")
                  [m (in-value (regexp-match #px"^([@$][^=]*?)([ \t]*=)(.*)$" f))]
                  [left (in-value (and m (let/ec no (each-part (second m) (lambda (p) (if (regexp-match? #rx"[.][.]" p) (area p (lambda () (no 'gone))) (one p (lambda () (no 'gone)))))))))]
                  #:unless (eq? left 'gone))
        (if m (if (regexp-match? #px"^[ \t]*'" (fourth m)) (raise (refused (format "\u201C~a\u201D is written in Emacs Lisp, so Rackmac cannot keep it right when the table changes." f))) (string-append left (third m) (right (fourth m) f))) f)))
    (list (string-join kept "::"))))

;; ------------------------------------------------------------------------------------------------ setting one

;; text: the line of formulas there is, or "". left: "$3" or "@2$3". new: what comes after its =, or "" for none. -> the line
(define (set-formula text left new)
  (define all (formulas-in text))
  (define (its? f) (let ([m (regexp-match #px"^([@$][^=]*?)[ \t]*=" f)]) (and m (string=? (second m) left))))
  (define words (string-trim (regexp-replace #px"^[ \t]*:?=" new "")))
  (define made (string-append left "=" words))
  (string-join (cond [(string=? words "") (filter (lambda (f) (not (its? f))) all)] [(ormap its? all) (map (lambda (f) (if (its? f) made f)) all)] [else (append all (list made))]) "::"))
