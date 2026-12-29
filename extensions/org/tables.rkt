#lang rackmac/part
;; What the commands do to a table. As in edits.rkt; a text in place of changes says why it cannot be done.
(require racket/list racket/string "parser.rkt" "edits.rkt" "dates.rkt" "formulas.rkt")
(provide lines-of set-cell cell-text align-table insert-row insert-rule delete-row insert-column delete-column new-table move-row move-column
         calculate-table calculate-tables formula-at set-table-formula (struct-out noted))

(define (table-at d place)
  (for/first ([t (in-list (nodes-of (org-text-tree d) 'table))]
              #:when (and (eq? (car (node-facts t)) 'org) (<= (node-inside t) place) (< place (node-inside-end t))))
    t))
(define (cell-at table place) (for/first ([c (in-list (nodes-of table 'table-cell))] #:when (at-place? c place)) c))
(define (words-of s c) (substring s (node-inside c) (node-inside-end c)))
(define (cell-text d place) (let* ([t (table-at d place)] [c (and t (cell-at t place))]) (and c (words-of (org-text-text d) c))))
;; Its rows: a list of texts, or for a line drawn across it how many columns that line has.
(define (rows-of s table) (for/list ([r (in-list (node-children table))]) (if (eq? (car (node-facts r)) 'rule) (add1 (length (regexp-match* #rx"[+]" s (node-begin r) (node-end r)))) (for/list ([c (in-list (node-children r))]) (words-of s c)))))
(define (row-at table place) (index-where (node-children table) (lambda (r) (at-place? r place))))
(define (column-at table place)        ; of the cell at the place, or of the nearest one before it
  (define row (list-ref (node-children table) (row-at table place)))
  (max 0 (sub1 (count (lambda (c) (<= (node-begin c) place)) (if (null? (node-children row)) (list row) (node-children row))))))

;; ------------------------------------------------------------------------------------------------ how wide it is

;; As it shows: of a link its words. Chinese, Japanese and Korean characters take two places, and marks on a letter none.
(define (width s)
  (define shown (regexp-replace* #px"\\[\\[([^]]*)\\](?:\\[([^]]+)\\])?\\]" s (lambda (_all address words) (or words address))))
  (for/sum ([c (in-string (regexp-replace* #px"\\p{Mn}|\\p{Me}|\\p{Cf}" shown ""))])
    (define n (char->integer c))
    (cond [(or (<= #x1100 n #x115F) (<= #x2E80 n #x303E) (<= #x3041 n #xA4CF) (<= #xAC00 n #xD7A3) (<= #xF900 n #xFAFF) (<= #xFE30 n #xFE6F) (<= #xFF00 n #xFF60) (<= #xFFE0 n #xFFE6) (<= #x1F300 n #x1F64F) (<= #x1F900 n #x1F9FF) (<= #x20000 n #x3FFFD)) 2]
          [else 1])))
(define number-rx #px"^(?:[<>]?[-+^.0-9]*[0-9][-+^.0-9eEdDx()%:]*|[<>]?[-+]?0[xX][0-9a-fA-F.]+|nan|[-+u]?inf)$")
(define cookie-rx #px"^<([lrc]?)([0-9]*)>$")
;; Where the words of each column stand: 'left, 'right or 'center. Those of a column whose filled cells are mostly numbers are at the right.
(define (sides rows columns)
  (for/list ([k (in-range columns)])
    (define cells (for*/list ([r (in-list rows)] #:when (and (pair? r) (< k (length r)))) (list-ref r k)))
    (define said (for/or ([c (in-list cells)]) (let ([m (regexp-match cookie-rx c)]) (and m (not (string=? (cadr m) "")) (cadr m)))))
    (define filled (filter (lambda (c) (not (or (string=? c "") (regexp-match? cookie-rx c)))) cells))
    (cond [said (case said [("l") 'left] [("r") 'right] [else 'center])]
          [(and (pair? filled) (>= (* 2 (count (lambda (c) (regexp-match? number-rx c)) filled)) (length filled))) 'right]
          [else 'left])))
;; Lines alone, with no cells left between them, say by their crosses how many columns there were.
(define (columns-of rows)
  (define cells (filter pair? rows))
  (apply max 1 (if (null? cells) (filter number? rows) (map length cells))))
;; -> the lines of the table, without what is before and after them.
(define (lines-of rows)
  (define columns (columns-of rows))
  (define widths (for/list ([k (in-range columns)]) (for/fold ([w 1]) ([r (in-list rows)] #:when (and (pair? r) (< k (length r)))) (max w (width (list-ref r k))))))
  (define all-sides (sides rows columns))
  (for/list ([r (in-list rows)])
    (if (number? r)
        (string-append "|" (string-join (for/list ([w (in-list widths)]) (make-string (+ w 2) #\-)) "+") "|")
        (string-append* "|" (for/list ([w (in-list widths)] [side (in-list all-sides)] [k (in-naturals)])
                              (define x (if (< k (length r)) (list-ref r k) ""))
                              (define room (- w (width x)))
                              (define left (case side [(left) 0] [(right) room] [else (quotient room 2)]))
                              (string-append " " (make-string left #\space) x (make-string (- room left) #\space) " |"))))))

;; ------------------------------------------------------------------------------------------------ changes

;; rows: each as (cons row its-node), or (cons row #f) for a new one. Only the lines that are other than before are changed. The caret goes to
;; the cell in this row and column.
(define (written s table rows row column)
  (define old (node-children table))
  (define lines (lines-of (map car rows)))
  (define first-line (substring s (node-begin (first old)) (node-end (first old))))
  (define indent (car (regexp-match #px"^[ \t]*" first-line)))
  (define newline (if (regexp-match? #rx"\r\n" first-line) "\r\n" "\n"))
  (define (parts r)                    ; its indentation and its end
    (define t (substring s (node-begin r) (node-end r)))
    (values (car (regexp-match #px"^[ \t]*" t)) (car (regexp-match #px"[ \t]*\r?\n?$" t))))
  (define gone (for/list ([r (in-list old)] #:unless (memq r (map cdr rows))) (list (node-begin r) (node-end r) "")))
  (define last-open? (not (regexp-match? #rx"\n$" s (node-begin (last old)) (node-end (last old)))))
  (define-values (changes at caret)
    (for/fold ([changes '()] [at (node-begin (first old))] [caret 0]) ([r (in-list rows)] [line (in-list lines)] [k (in-naturals)])
      (define node (cdr r))
      (define-values (before end) (if node (parts node) (values indent newline)))
      (define new (string-append before line end))
      (values (cond [(not node) (list* (list at at (if (and last-open? (= at (node-end (last old)))) (string-append newline before line) new)) changes)]
                    [(string=? new (substring s (node-begin node) (node-end node))) changes]
                    [else (cons (list (node-begin node) (node-end node) new) changes)])
              (if node (node-end node) at)
              (if (< k row) (+ caret (string-length new)) caret))))
  (define its-line (list-ref lines (min row (sub1 (length lines)))))
  (define bars (regexp-match-positions* #rx"[|+]" its-line))
  (moved (sort (append (reverse changes) gone) (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cadr a) (cadr b))))))
         (+ (node-begin (first old)) caret (string-length indent) (+ 2 (car (list-ref bars (min column (max 0 (- (length bars) 2)))))))))

;; change: the table's rows as `written` takes them, the row and the column of the place -> such rows, the row and the column for the caret, and for a change of columns the number
;; that each has afterwards, #f for one that is gone, and for rows that change places the same of the rows. The formulas name rows and columns by number, so they are changed with them. moves?: rows or columns only change places.
(define ((changing change #:moves? [moves? #f]) d place)
  (define s (org-text-text d))
  (define table (table-at d place))
  (cond
    [(not table) #f]
    [else
     (define-values (rows row column more its-rows) (change* change (map cons (rows-of s table) (node-children table)) (row-at table place) (column-at table place)))
     (define its-lines (formula-lines s table))
     (cond [(string? rows) rows]
           [(null? rows) (list (list (node-inside table) (if (null? its-lines) (node-inside-end table) (formulas-end s its-lines)) ""))]
           [else
            (define answer (written s table rows row column))
            (define formulas (map (lambda (l) (cons l (renumbered (second l) (or its-rows (row-numbers table rows)) more (not moves?)))) its-lines))
            (define refused (findf (lambda (f) (string? (cdr f))) formulas))
            (cond [refused (cdr refused)]
                  [else (moved (append (moved-changes answer)
                                       (for/list ([f (in-list formulas)] #:unless (string=? (second (car f)) (cadr f))) (list (first (car f)) (+ (first (car f)) (string-length (second (car f)))) (cadr f))))
                               (moved-caret answer))])])]))
(define (change* change rows row column)
  (call-with-values (lambda () (change rows row column)) (case-lambda [(rows row column) (values rows row column values #f)] [(rows row column numbers) (values rows row column numbers #f)] [(rows row column numbers its-rows) (values rows row column numbers its-rows)])))
(define (formulas-end s lines) (min (string-length s) (add1 (line-end s (first (last lines)) (string-length s)))))
;; The number that a row had -> the one it has.
(define (row-numbers table rows)
  (define (numbered nodes) (for/fold ([h (hasheq)] [n 1] #:result h) ([x (in-list nodes)]) (if (or (not x) (not (eq? (car (node-facts x)) 'rule))) (values (if x (hash-set h x n) h) (add1 n)) (values h n))))
  (define new (numbered (for/list ([r (in-list rows)] #:unless (and (not (cdr r)) (number? (car r)))) (cdr r))))
  (define now (for/hash ([(x n) (in-hash (numbered (node-children table)))]) (values n (hash-ref new x #f))))
  (lambda (n) (hash-ref now n n)))

(define align-table (changing (lambda (rows row column) (values rows row column))))
(define (columns-in rows) (columns-of (map car rows)))
(define (no-cells? rows) (not (ormap (lambda (r) (pair? (car r))) rows)))
(define no-cells "This table has no cells.")
(define (put-in l k x) (append (take l k) (list x) (drop l k)))
(define (insert-row above?)
  (changing (lambda (rows row column)
              (define at (if above? row (add1 row)))
              (values (put-in rows at (cons (make-list (columns-in rows) "") #f)) at column))))
(define insert-rule (changing (lambda (rows row column) (values (put-in rows (add1 row) (cons 1 #f)) row column))))
(define delete-row
  (changing (lambda (rows row column)
              (values (append (take rows row) (drop rows (add1 row))) (min row (max 0 (- (length rows) 2))) column))))
(define ((on-cells change) rows)
  (define columns (columns-in rows))
  (for/list ([r (in-list rows)]) (if (pair? (car r)) (cons (change (append (car r) (make-list (- columns (length (car r))) ""))) (cdr r)) r)))
(define (insert-column left?)
  (changing (lambda (rows row column)
              (define at (if left? column (add1 column)))
              (if (no-cells? rows) (values no-cells 0 0) (values ((on-cells (lambda (l) (put-in l at ""))) rows) row at (lambda (n) (if (> n at) (add1 n) n)))))))
(define delete-column
  (changing (lambda (rows row column)
              (cond [(no-cells? rows) (values no-cells 0 0)]
                    [(= (columns-in rows) 1) (values "This is the only column of the table." 0 0)]
                    [else (values ((on-cells (lambda (l) (append (take l column) (drop l (add1 column))))) rows) row (max 0 (min column (- (columns-in rows) 2)))
                                  (lambda (n) (cond [(= n (add1 column)) #f] [(> n (add1 column)) (sub1 n)] [else n])))]))))
(define (swapped l i j) (for/list ([_x (in-list l)] [k (in-naturals)]) (list-ref l (cond [(= k i) j] [(= k j) i] [else k]))))
(define (move-row up?)
  (changing #:moves? #t
            (lambda (rows row column)
              (define to (if up? (sub1 row) (add1 row)))
              (define (data? i) (pair? (car (list-ref rows i))))
              (define (number-of i) (add1 (count (lambda (r) (pair? (car r))) (take rows i))))
              ;; what the lines say changes places, and the lines stay
              (if (< -1 to (length rows))
                  (values (map cons (swapped (map car rows) row to) (map cdr rows)) to column values
                          (if (and (data? row) (data? to))
                              (let ([a (number-of row)] [b (number-of to)]) (lambda (n) (cond [(= n a) b] [(= n b) a] [else n])))
                              values))
                  (values (if up? "This is the first row of the table." "This is the last row of the table.") 0 0)))))
(define (move-column left?)
  (changing #:moves? #t
            (lambda (rows row column)
              (define to (if left? (sub1 column) (add1 column)))
              (cond [(no-cells? rows) (values no-cells 0 0)]
                    [(< -1 to (columns-in rows))
                     (values ((on-cells (lambda (l) (swapped l column to))) rows) row to (lambda (n) (cond [(= n (add1 column)) (add1 to)] [(= n (add1 to)) (add1 column)] [else n])))]
                    [else (values (if left? "This is the first column of the table." "This is the last column of the table.") 0 0)]))))

;; The cell at `place` says `new`. It keeps its width when the text fits; otherwise the columns of that table are set again.
(define (set-cell d place new)
  (define s (org-text-text d))
  (define table (table-at d place))
  (define cell (and table (cell-at table place)))
  (define text (string-replace (regexp-replace* #px"\\s+" (string-trim new) " ") "|" "\\vert{}"))
  (cond
    [(not cell) #f]
    [(string=? text (words-of s cell)) '()]
    [else
     (define end (if (char=? (string-ref s (sub1 (node-end cell))) #\|) (sub1 (node-end cell)) (node-end cell)))
     (define room (width (substring s (node-begin cell) end)))
     (define its (width text))
     (cond
       [(<= (+ 2 its) room)
        (define left (max 1 (min (- (node-inside cell) (node-begin cell)) (- room 1 its))))
        ;; What stood at the right side of its cell stays there.
        (define right? (and (> left 1) (= 1 (- end (node-inside-end cell)))))
        (define before (if right? (- room 1 its) left))
        (list (list (node-begin cell) end (string-append (make-string before #\space) text (make-string (- room before its) #\space))))]
       [else
        (define rows
          (for/list ([r (in-list (node-children table))] [t (in-list (rows-of s table))])
            (cons (if (number? t) t (for/list ([c (in-list (node-children r))] [x (in-list t)]) (if (eq? c cell) text x))) r)))
        (written s table rows (row-at table place) (column-at table place))])]))

;; A table with this many columns, on lines of its own at `place`.
(define (new-table d place columns)
  (define s (org-text-text d))
  (define end (words-end s place))
  (define newline (newline-at s place))
  (define empty? (= (blank-from s (line-start s place)) end))
  (define rows (list (make-list columns "") 1 (make-list columns "")))
  (define text (string-join (lines-of (map (lambda (r) (if (pair? r) (map (lambda (_) "") r) r)) rows)) newline))
  (define at (if empty? (line-start s place) end))
  (moved (list (list at end (string-append (if empty? "" newline) text))) (+ at 2 (if empty? 0 (string-length newline)))))

;; ------------------------------------------------------------------------------------------------ formulas

;; Changes, and what the person is told about them.
(struct noted (answer words))

;; The table around `place`, or the one whose formulas it is in, and the line of those that counts: the one at the place, else the first.
(define (table-with-formulas d place)
  (define s (org-text-text d))
  (define (its-end t) (let ([l (formula-lines s t)]) (if (null? l) (node-inside-end t) (formulas-end s l))))
  (define t (for/first ([t (in-list (nodes-of (org-text-tree d) 'table))] #:when (and (eq? (car (node-facts t)) 'org) (<= (node-inside t) place) (or (< place (its-end t)) (= place (its-end t) (string-length s))))) t))
  (define lines (if t (formula-lines s t) '()))
  (values t (or (for/first ([l (in-list lines)] #:when (<= (line-start s (first l)) place (+ (first l) (string-length (second l))))) l) (and (pair? lines) (first lines)))))

;; What a name stands for that the table does not say itself: a constant of the file, or a property of the heading.
(define ((names-around d table) name)
  (define s (org-text-text d))
  (define path (path-to (org-text-tree d) (node-begin table)))
  (define its
    (cond
      [(regexp-match #px"^PROP_(.+)$" name) => (lambda (m) (or (for/or ([h (in-list (reverse path))]) (property s h (second m))) (property s (org-text-tree d) (second m))))]
      [else (for*/fold ([last-one #f]) ([line (in-list (regexp-match* #px"(?mi:^[ \t]*#\\+constants:([^\r\n]*))" s #:match-select second))] [m (in-list (regexp-match* #px"([^\\s=]+)=(\\S+)" line #:match-select rest))] #:when (string=? (first m) name)) (second m))]))
  (and its (list 'words its)))
(define ((table-called d) name)
  (define s (org-text-text d))
  (define (its-name t) (regexp-match (pregexp (string-append "(?mi:^[ \t]*#\\+(?:name|tblname):[ \t]*)" (regexp-quote name) "[ \t]*(?:\r|\n)")) s (node-begin t) (node-inside t)))
  (for/first ([t (in-list (nodes-of (org-text-tree d) 'table))] #:when (and (eq? (car (node-facts t)) 'org) (its-name t))) (rows-of s t)))

(define no-formula "This table has no formulas. Column Formula and Cell Formula in the menu Table add one.")
(define (worked-out-changes d table line place now)       ; -> (list moved problems), or a text that says why not
  (define s (org-text-text d))
  (define its (table-worked-out (rows-of s table) (second line) (names-around d table) (table-called d) now))
  (cond [(string? its) its]
        [else
         (define in? (< place (node-inside-end table)))
         (define answer (written s table (map cons (worked-out-rows its) (node-children table)) (if in? (row-at table place) 0) (if in? (column-at table place) 0)))
         (list (if in? answer (moved-changes answer)) (worked-out-problems its))]))
(define (told answer problems)
  (cond [(null? problems) answer] [else (noted answer (string-append (first problems) (if (null? (rest problems)) "" (format " And ~a more." (length (rest problems)))) " Such cells say #ERROR."))]))
(define (calculate-table d place now)
  (define-values (table line) (table-with-formulas d place))
  (cond [(not table) #f] [(not line) no-formula]
        [else (define its (worked-out-changes d table line place now)) (if (string? its) its (apply told its))]))
;; Each table of the file, in the order that they stand; one that uses another before it has what that one gives.
(define (calculate-tables d _place now)
  (define s (org-text-text d))
  (define places (for/list ([t (in-list (nodes-of (org-text-tree d) 'table))] [i (in-naturals)] #:when (and (eq? (car (node-facts t)) 'org) (pair? (formula-lines s t)))) i))
  (define-values (end problems)
    (for/fold ([d d] [problems '()]) ([i (in-list places)])
      (define table (list-ref (nodes-of (org-text-tree d) 'table) i))
      (define its (worked-out-changes d table (first (formula-lines (org-text-text d) table)) (node-end table) now))
      (if (string? its) (values d (cons its problems)) (values (if (null? (first its)) d (read-document (apply-changes (org-text-text d) (first its)))) (append (reverse (second its)) problems)))))
  (and (pair? places) (let ([answer (difference s (org-text-text end))]) (if (null? problems) answer (noted answer (string-join (reverse problems) " "))))))
(define (difference a b)
  (define least (min (string-length a) (string-length b)))
  (define from (let loop ([i 0]) (if (and (< i least) (char=? (string-ref a i) (string-ref b i))) (loop (add1 i)) i)))
  (define same (let loop ([k 0]) (if (and (< k (- least from)) (char=? (string-ref a (- (string-length a) k 1)) (string-ref b (- (string-length b) k 1)))) (loop (add1 k)) k)))
  (if (string=? a b) '() (list (list from (- (string-length a) same) (substring b from (- (string-length b) same))))))

;; The formula of the column, or with cell? of the cell, at `place`: what stands after its =, or #f where there is no table.
(define (formula-name table place cell?)
  (define n (for/sum ([r (in-list (take (node-children table) (row-at table place)))]) (if (eq? (car (node-facts r)) 'rule) 0 1)))
  (string-append (if cell? (format "@~a" (add1 n)) "") (format "$~a" (add1 (column-at table place)))))
(define ((formula-at cell?) d place)
  (define-values (table line) (table-with-formulas d place))
  (define name (and line (< place (node-inside-end table)) (formula-name table place cell?)))
  (and name (for/or ([f (in-list (map string-trim (string-split (second line) "::")))]) (let ([m (regexp-match #px"^([@$][^=]*?)[ \t]*=(.*)$" f)]) (and m (string=? (second m) name) (string-trim (third m)))))))
;; It is written under the table, and the table is worked out.
(define ((set-table-formula cell?) d place new now)
  (define s (org-text-text d))
  (define table (table-at d place))
  (define lines (if table (formula-lines s table) '()))
  (cond
    [(not table) #f]
    [(and cell? (eq? (car (node-facts (list-ref (node-children table) (row-at table place)))) 'rule)) #f]
    [else
     (define text (set-formula (if (pair? lines) (second (first lines)) "") (formula-name table place cell?) (string-trim new)))
     (define newline (newline-at s (node-inside table)))
     (define end (node-inside-end table))
     (define indent (indent-at s (node-inside table)))
     (define change
       (cond [(and (pair? lines) (string=? text "")) (define from (line-start s (first (first lines)))) (list from (min (string-length s) (add1 (line-end s from (string-length s)))) "")]
             [(pair? lines) (list (first (first lines)) (+ (first (first lines)) (string-length (second (first lines)))) text)]
             [(string=? text "") #f]
             [else (define open? (not (char=? (string-ref s (sub1 end)) #\newline)))
                   (list end end (string-append (if open? newline "") indent "#+TBLFM: " text (if open? "" newline)))]))
     (define after (if change (apply-changes s (list change)) s))
     (define worked (if (string=? text "") '() (calculate-table (read-document after) place now)))
     (cond [(string? worked) worked]
           [else
            (define-values (answer words) (if (noted? worked) (values (noted-answer worked) (noted-words worked)) (values worked #f)))
            (define end-text (apply-changes after (if (moved? answer) (moved-changes answer) answer)))
            (define all (moved (difference s end-text) (if (moved? answer) (moved-caret answer) place)))
            (if words (noted all words) all)])]))
