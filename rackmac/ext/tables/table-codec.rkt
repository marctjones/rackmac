#lang racket/base
;; The bytes of a delimited file, and the edits the grid makes to its text (TEXT-ENGINE-DESIGN §4.5 and §10,
;; question 2, "View over text"; PLAN-2026-12-13 §2.3, D5b). Pure: no GUI, no tab, no state. table-document.rkt
;; and lang-table.rkt call it, and the tests do too.
;;
;; The text is the document. A CSV or TSV tab holds the file's text exactly (line endings as the file has
;; them), and the structure field's CSV tree (table/csv-structure.rkt) says where each record and field
;; is. There is no table model: every grid command is a list of replacements on the text, which the document
;; applies as one transaction, so one undo step. So:
;;   - a file opened and saved with no edit is byte for byte the same: `decode-table-bytes` keeps every
;;     character (`decode-text`, not `decode-file`, which would normalize line endings) and
;;     `table-file-bytes` encodes it back with no line-ending conversion, in the file's own encoding
;;     (a byte order mark, UTF-16, Windows-1252...);
;;   - a cell edit replaces that field's characters and nothing else; a row or column command replaces only
;;     the records it changes, and a record it moves keeps its bytes (quoting and all);
;;   - a new or changed field is written by delimited.rkt's rules: a field that was quoted stays quoted, one
;;     that needs quotes gets them, a new one follows the file's quoting style (`sniff-style`), and a line
;;     break inside a quoted field is the file's own line ending.
;; Terminators belong to positions, not to rows: moving or sorting rows keeps the file's line endings where
;; they were, and a file with no final line ending still has none after rows are appended or moved.
;;
;; Every edit function returns a list of replacements `(list from to string)`, sorted and not overlapping
;; (rackmac-text's `changes` takes them as they are), or '() for no change, or a string: why it was refused.
(require racket/list racket/string
         "../../fileio.rkt" "../../text-lib.rkt" "csv-structure.rkt"
         (only-in "../../table/delimited.rkt" needs-quotes? quote-text numeric? sniff-style)
         (only-in "../../table/ops.rkt" natural-compare))
(provide decode-table-bytes table-file-bytes table-file-extension unclosed-quote-note
         (struct-out table-dialect) table-dialect-of
         table-columns table-cell-value record-values cell-token
         set-cells-edit replace-range-edit
         insert-rows-edit delete-rows-edit move-rows-edit sort-rows-edit
         insert-columns-edit delete-columns-edit move-columns-edit)

;; ---- the file ---------------------------------------------------------------------------------------

;; The extension without its dot ("csv"), lower case, or #f.
(define (table-file-extension path)
  (and path
       (let ([m (regexp-match #rx"[.]([^./\\]*)$" (if (path? path) (path->string path) path))])
         (and m (string-downcase (cadr m))))))

;; bytes -> (values text encoding note): the file's characters, line endings and all. Encoding 'binary when
;; the file has a NUL byte (then it is not a table).
(define (decode-table-bytes bs) (decode-text bs))

;; What Save writes: the text in the encoding it was read in, line endings untouched. Raises
;; exn:fail:rackmac-encoding (a sentence) when a character does not fit that encoding.
(define (table-file-bytes str enc) (encode-text str enc "\n"))

;; The sentence for a quote that never closes, at position pos of text t.
(define (unclosed-quote-note t pos)
  (format "A quote mark on line ~a never closes, so this file is shown as text. Fix it, then close and open the file again."
          (text-offset->line t pos)))

;; ---- the dialect ------------------------------------------------------------------------------------

;; delimiter: a character (the tree's). style: how new fields are quoted ('minimal 'all 'text 'mixed).
;; eol: the line ending of new rows and of line breaks inside quoted fields (the file's most common one).
(struct table-dialect (delimiter style eol) #:transparent)

(define (table-dialect-of t tr)
  (define n (csv-record-count tr))
  (define head-end (if (zero? n) 0 (csv-record-next tr (min 99 (sub1 n)))))
  (define style (sniff-style (text-ref-string t 0 head-end) (csv-tree-delimiter tr)))
  (table-dialect (csv-tree-delimiter tr) style (majority-eol t tr)))

;; Ties go to LF, then CRLF, as the reader's did.
(define (majority-eol t tr)
  (define-values (lf crlf cr)
    (for/fold ([lf 0] [crlf 0] [cr 0]) ([i (in-range (csv-record-count tr))])
      (case (csv-record-terminator-length tr i)
        [(0) (values lf crlf cr)]
        [(2) (values lf (add1 crlf) cr)]
        [else (if (char=? (text-char-ref t (csv-record-end tr i)) #\return)
                  (values lf crlf (add1 cr))
                  (values (add1 lf) crlf cr))])))
  (cond [(and (>= lf crlf) (>= lf cr)) "\n"] [(>= crlf cr) "\r\n"] [else "\r"]))

;; ---- reading cells ----------------------------------------------------------------------------------

;; The number of columns: the most fields any record has (a short record's missing cells are empty).
(define (table-columns tr)
  (for/fold ([m 0]) ([i (in-range (csv-record-count tr))]) (max m (csv-record-field-count tr i))))

(define (table-cell-value t tr r c)
  (if (and (< r (csv-record-count tr)) (< c (csv-record-field-count tr r)))
      (let ([f (csv-field-range tr r c)]) (csv-field-value t (car f) (cdr f)))
      ""))

(define (record-values t tr r)
  (for/list ([k (in-range (csv-record-field-count tr r))]) (table-cell-value t tr r k)))

;; A field as the document holds it: its raw text (quotes and all), kept byte for byte when written back.
(struct raw (text))
(define (record-raws t tr r)
  (for/list ([k (in-range (csv-record-field-count tr r))])
    (define f (csv-field-range tr r k))
    (raw (text-ref-string t (car f) (cdr f)))))

;; ---- writing a field --------------------------------------------------------------------------------

;; How value is written in a field whose raw text was old (#f for a new field).
(define (cell-token value old d)
  (define delim (table-dialect-delimiter d))
  (define (quoted) (quote-text value #\" (table-dialect-eol d)))
  (cond
    [(and old (equal? (csv-token-value old) value)) old]
    [(and old (> (string-length old) 0) (char=? (string-ref old 0) #\")) (quoted)]
    [(needs-quotes? value delim #\") (quoted)]
    [else
     (case (table-dialect-style d)
       [(all) (quoted)]
       [(text) (if (or (string=? value "") (numeric? value)) value (quoted))]
       [else value])]))

;; A record's text from its fields: each a `raw` (kept) or a string (a value, written by cell-token).
(define (record-text fields d)
  (string-join (for/list ([f (in-list fields)]) (if (raw? f) (raw-text f) (cell-token f #f d)))
               (string (table-dialect-delimiter d))))

;; ---- replacing records ------------------------------------------------------------------------------

(define (terminator t tr i) (text-ref-string t (csv-record-end tr i) (csv-record-next tr i)))
(define (final-unterminated? tr)
  (define n (csv-record-count tr))
  (and (> n 0) (zero? (csv-record-terminator-length tr (sub1 n)))))

;; Records a to b (exclusive) replaced by rows, one replacement. A row is an old record's index (its text
;; kept) or a list of fields (record-text's). Terminators stay with positions: new row k takes the old
;; terminator at a + k, or the dialect's line ending past the old ones; and a file with no final line ending
;; keeps none.
(define (rows-replacement t tr d a b rows)
  (define n (csv-record-count tr))
  (define len (text-length t))
  (define (start i) (if (< i n) (csv-record-start tr i) len))
  (define unterm? (final-unterminated? tr))
  (define old-terms (for/list ([i (in-range a b)]) (terminator t tr i)))
  (define m (length rows))
  (cond
    [(zero? m)
     (cond
       [(= a b) '()]
       ;; the last records go, and the file had no final line ending: the record before them loses its own
       [(and (= b n) unterm? (> a 0)) (list (list (csv-record-end tr (sub1 a)) len ""))]
       [else (list (list (start a) (start b) ""))])]
    [else
     (define eol (table-dialect-eol d))
     (define to-end? (= b n))
     (define prefix (if (and (= a n) unterm?) eol ""))   ; appending after a last record with no ending
     (define out (open-output-string))
     (write-string prefix out)
     (for ([row (in-list rows)] [k (in-naturals)])
       (write-string (if (exact-integer? row)
                         (text-ref-string t (csv-record-start tr row) (csv-record-end tr row))
                         (record-text row d))
                     out)
       (define last? (= k (sub1 m)))
       (write-string (cond
                       [(and last? to-end? unterm?) ""]
                       [(and (< k (length old-terms)) (not (string=? (list-ref old-terms k) ""))) (list-ref old-terms k)]
                       [else eol])
                     out))
     (list (list (start a) (start b) (get-output-string out)))]))

;; One replacement per record that f changes: (f i raws) gives the record's new fields, or #f to keep it.
(define (records-replacements t tr d f)
  (for*/list ([i (in-range (csv-record-count tr))]
              [new (in-value (f i (record-raws t tr i)))]
              #:when new)
    (list (csv-record-start tr i) (csv-record-end tr i) (record-text new d))))

;; ---- cells ------------------------------------------------------------------------------------------

;; cells: (list row column value) ... Each changed field's characters are replaced and nothing else; a cell
;; past a short record's last field rewrites that record (with its new delimiters); a cell below the last
;; record appends rows (as wide as the table) in the same edit.
(define (set-cells-edit t tr d cells)
  (define n (csv-record-count tr))
  (define changed (filter (lambda (x) (not (equal? (caddr x) (table-cell-value t tr (car x) (cadr x))))) cells))
  (define by-row (group-by car changed))
  (define-values (inside below) (partition (lambda (g) (< (caar g) n)) by-row))
  (define in-records
    (append*
     (for/list ([g (in-list (sort inside < #:key caar))])
       (define r (caar g))
       (define k (csv-record-field-count tr r))
       (cond
         [(for/and ([x (in-list g)]) (< (cadr x) k))
          (sort (for/list ([x (in-list g)])
                  (define f (csv-field-range tr r (cadr x)))
                  (list (car f) (cdr f) (cell-token (caddr x) (text-ref-string t (car f) (cdr f)) d)))
                < #:key car)]
         [else
          (define width (max k (add1 (apply max (map cadr g)))))
          (define raws (record-raws t tr r))
          (define fields (for/list ([c (in-range width)])
                           (define x (assv c (map cdr g)))
                           (cond [x (cadr x)] [(< c k) (list-ref raws c)] [else ""])))
          (list (list (csv-record-start tr r) (csv-record-end tr r) (record-text fields d)))]))))
  (define appended
    (cond
      [(null? below) '()]
      [else
       (define last-r (apply max (map caar below)))
       (define width (max (table-columns tr) (add1 (apply max (map cadr (append* below))))))
       (define rows (for/list ([r (in-range n (add1 last-r))])
                      (define g (assv r (map (lambda (g) (cons (caar g) (map cdr g))) below)))
                      (for/list ([c (in-range width)])
                        (define x (and g (assv c (cdr g))))
                        (if x (cadr x) ""))))
       (rows-replacement t tr d n n rows)]))
  (append in-records appended))

;; The text from s to e replaced by str, trimmed to the characters that differ (Replace All gives the whole
;; text back with a few words changed).
(define (replace-range-edit t s e str)
  (define old (text-ref-string t s e))
  (define lo (let loop ([i 0]) (if (and (< i (string-length old)) (< i (string-length str))
                                        (char=? (string-ref old i) (string-ref str i)))
                                   (loop (add1 i)) i)))
  (define hi (let loop ([j 0]) (if (and (< j (- (string-length old) lo)) (< j (- (string-length str) lo))
                                        (char=? (string-ref old (- (string-length old) j 1))
                                                (string-ref str (- (string-length str) j 1))))
                                   (loop (add1 j)) j)))
  (if (and (= lo (string-length old)) (= lo (string-length str)))
      '()
      (list (list (+ s lo) (- e hi) (substring str lo (- (string-length str) hi))))))

;; ---- rows -------------------------------------------------------------------------------------------

;; count empty rows, each `width` fields, before row pos (pos = the record count appends).
(define (insert-rows-edit t tr d pos count width)
  (rows-replacement t tr d pos pos (for/list ([i (in-range count)]) (make-list (max 1 width) ""))))

(define (delete-rows-edit t tr d r0 count)
  (rows-replacement t tr d r0 (+ r0 count) '()))

;; count rows from r0 moved so that they start at row `to`.
(define (move-rows-edit t tr d r0 count to)
  (define lo (min r0 to)) (define hi (+ (max r0 to) count))
  (define block (range r0 (+ r0 count)))
  (define rest (filter (lambda (i) (not (<= r0 i (+ r0 count -1)))) (range lo hi)))
  (define order (append (take rest (- to lo)) block (drop rest (- to lo))))
  (rows-replacement t tr d lo hi order))

;; The rows below the first `header` sorted by column c, naturally (numbers by value); blank cells last
;; either way; a stable sort, so equal rows keep their order.
(define (sort-rows-edit t tr d header c ascending?)
  (define n (csv-record-count tr))
  (define keyed (for/list ([i (in-range header n)]) (cons (table-cell-value t tr i c) i)))
  (define (before? x y)
    (define a (car x)) (define b (car y))
    (cond [(string=? a "") #f]
          [(string=? b "") #t]
          [else (let ([k (natural-compare a b)]) (if ascending? (< k 0) (> k 0)))]))
  (define order (map cdr (sort keyed before?)))
  (if (equal? order (range header n))
      '()
      (rows-replacement t tr d header n order)))

;; ---- columns ----------------------------------------------------------------------------------------
;; A record shorter than the columns a command touches is left alone when none of its fields move (a short
;; record's missing cells are empty already).

(define (insert-columns-edit t tr d pos count)
  (records-replacements t tr d
                        (lambda (i raws)
                          (and (>= (length raws) pos)    ; a record that ends at pos grows there too
                               (append (take raws pos) (make-list count "") (drop raws pos))))))

(define (delete-columns-edit t tr d c0 count)
  (records-replacements t tr d
                        (lambda (i raws)
                          (define k (length raws))
                          (and (> k c0)
                               (let ([kept (append (take raws c0) (drop raws (min k (+ c0 count))))])
                                 (if (null? kept) (list "") kept))))))

;; count columns from c0 moved so that they start at column `to`.
(define (move-columns-edit t tr d c0 count to)
  (define lo (min c0 to)) (define hi (+ (max c0 to) count))
  (records-replacements t tr d
                        (lambda (i raws)
                          (define k (length raws))
                          (and (> k lo)
                               (let* ([padded (append raws (make-list (max 0 (- hi k)) ""))]
                                      [block (take (drop padded c0) count)]
                                      [rest (append (take padded c0) (drop padded (+ c0 count)))])
                                 (append (take rest to) block (drop rest to)))))))
