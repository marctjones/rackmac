#lang rackmac/part
;; What the commands do to a table. As in edits.rkt; a text in place of changes says why it cannot be done.
(require racket/list racket/string "parser.rkt" "edits.rkt")
(provide lines-of set-cell cell-text align-table insert-row insert-rule delete-row insert-column delete-column new-table)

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

;; change: the table's rows as `written` takes them, the row and the column of the place -> such rows, the row and the column for the caret.
(define ((changing change #:formulas? [formulas? #f]) d place)
  (define s (org-text-text d))
  (define table (table-at d place))
  (cond
    [(not table) #f]
    ;; Formulas name cells by their numbers, which would be others then.
    [(and (not formulas?) (regexp-match? #px"(?i:#\\+tblfm:)" s (node-inside-end table) (node-end table))) "This table has formulas, which this command would make wrong."]
    [else
     (define-values (rows row column) (change (map cons (rows-of s table) (node-children table)) (row-at table place) (column-at table place)))
     (cond [(string? rows) rows] [(null? rows) (list (list (node-inside table) (node-inside-end table) ""))] [else (written s table rows row column)])]))

(define align-table (changing #:formulas? #t (lambda (rows row column) (values rows row column))))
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
              (if (no-cells? rows) (values no-cells 0 0) (values ((on-cells (lambda (l) (put-in l at ""))) rows) row at)))))
(define delete-column
  (changing (lambda (rows row column)
              (cond [(no-cells? rows) (values no-cells 0 0)]
                    [(= (columns-in rows) 1) (values "This is the only column of the table." 0 0)]
                    [else (values ((on-cells (lambda (l) (append (take l column) (drop l (add1 column))))) rows) row (max 0 (min column (- (columns-in rows) 2))))]))))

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
