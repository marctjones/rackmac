#lang racket/base
;; The CSV and TSV structure provider (rackmac/table/csv-structure.rkt; D5b part 1, #557). Pure, no
;; window. What it checks:
;;   - the edges, by hand: empty text, a trailing terminator, blank lines, CR/CRLF/LF, quotes mid-field,
;;     text after a closing quote, an unclosed quote;
;;   - agreement with the grid's reader (table/delimited.rkt's `read-delimited` and `sniff-dialect`) on the
;;     tabular corpus (tests/data/tabular) and on random texts: the same records, terminators and cells,
;;     each field's range slicing exactly the cell's token, the value equal to the cell's text;
;;   - the property: a state built, edited (one range or several, on the newest state or an older one, as
;;     an undo branch or a second view would), undone and redone, always carries the tree a fresh parse of
;;     its text gives, for a fixed and a sniffing provider; and the report is sound (records outside the
;;     changes it names are the old ones, shifted).
;;
;; 3,000 operations per provider by default, from a fixed seed:
;;   RACKMAC_CSV_STRUCTURE_OPS=30000 RACKMAC_CSV_STRUCTURE_SEED=7 raco test tests/text-engine-csv-structure-test.rkt
(require rackunit racket/list racket/string racket/file racket/path racket/runtime-path
         "../rackmac/ext/tables/csv-structure.rkt"
         "../rackmac/text-engine/structure.rkt"
         "../rackmac/mode.rkt"
         "../rackmac/ext/tables/delimited.rkt"
         "../rackmac/table/model.rkt"
         (only-in "../rackmac/fileio.rkt" decode-text)
         "../rally/rally-text/main.rkt")

(define-runtime-path tabular-dir "data/tabular")

(define op-count (or (let ([v (getenv "RACKMAC_CSV_STRUCTURE_OPS")]) (and v (string->number v))) 3000))
(define seed (or (let ([v (getenv "RACKMAC_CSV_STRUCTURE_SEED")]) (and v (string->number v))) 557))

(define (make-rng s)
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed s))
  rng)

(define (tree-of s p) (parse-csv-tree* p s))
(define (parse-csv-tree* p s) (fresh-structure-tree p (string->text s)))

;; records as (start term-length (field-range ...))
(define (records s [p csv-structure-provider]) (last (csv-tree-dump (tree-of s p))))
(define (fields s [p csv-structure-provider])
  (for/list ([r (records s p)]) (for/list ([f (caddr r)]) (substring s (car f) (cdr f)))))
(define (values-of s [p csv-structure-provider])
  (define t (string->text s))
  (for/list ([r (records s p)]) (for/list ([f (caddr r)]) (csv-field-value t (car f) (cdr f)))))

(define (new-state text p)
  (define s0 (make-editor-state text #:extensions (list (history-extension) structure-field)))
  (apply-transaction s0 (structure-provider-transaction s0 p)))

;; ---- by hand -------------------------------------------------------------------------------------

(test-case "records and fields: the edges"
  (check-equal? (records "") '())
  (check-equal? (fields "a,b\n1,2\n") '(("a" "b") ("1" "2")))         ; no empty last record
  (check-equal? (fields "a,b\n1,2") '(("a" "b") ("1" "2")))
  (check-equal? (fields "a\n\nb\n") '(("a") ("") ("b")))               ; a blank line: one empty field
  (check-equal? (records "a\n\nb\n") '((0 1 ((0 . 1))) (2 1 ((2 . 2))) (3 1 ((3 . 4)))))
  (check-equal? (fields "\n") '(("")))
  (check-equal? (fields ",") '(("" "")))
  (check-equal? (records "a,b\r\nc\rd\ne") '((0 2 ((0 . 1) (2 . 3))) (5 1 ((5 . 6))) (7 1 ((7 . 8))) (9 0 ((9 . 10)))))
  ;; a quote mid-field is a character; text after a closing quote stays in the field
  (check-equal? (fields "a\"b,c\n") '(("a\"b" "c")))
  (check-equal? (fields "\"a\"b,c\n") '(("\"a\"b" "c")))
  (check-equal? (values-of "\"a\"b,c\n") '(("ab" "c")))
  ;; quoted: delimiters, doubled quotes and line breaks inside
  (check-equal? (fields "\"a,b\",\"say \"\"hi\"\"\"\r\n\"x\r\ny\",z\n")
                '(("\"a,b\"" "\"say \"\"hi\"\"\"") ("\"x\r\ny\"" "z")))
  (check-equal? (values-of "\"a,b\",\"say \"\"hi\"\"\"\r\n\"x\r\ny\",z\n") '(("a,b" "say \"hi\"") ("x\ny" "z")))
  (check-equal? (values-of "\"\",x") '(("" "x")))
  ;; TSV: commas are characters
  (check-equal? (fields "a,b\tc\n" tsv-structure-provider) '(("a,b" "c")))
  ;; a lone CR as the last character ends the record; CR then LF is one terminator
  (check-equal? (records "a\r") '((0 1 ((0 . 1)))))
  (check-equal? (records "a\r\n") '((0 2 ((0 . 1))))))

(test-case "an unclosed quote: no exception, the rest of the text is one record, and the tree says where"
  (define s "a,b\n1,\"open,2\n3,4\n")
  (define tr (tree-of s csv-structure-provider))
  (check-equal? (csv-tree-unclosed tr) 6)
  (check-equal? (fields s) '(("a" "b") ("1" "\"open,2\n3,4\n")))
  (check-equal? (csv-record-terminator-length tr 1) 0)
  (check-equal? (csv-tree-unclosed (tree-of "\"" csv-structure-provider)) 0)
  (check-equal? (fields "\"") '(("\"")))
  (check-false (csv-tree-unclosed (tree-of "\"a\"\n" csv-structure-provider))))

(test-case "the indexed accessors and the generic nodes"
  (define s "h1,h2\r\n\"a,1\",b\r\nc,d")
  (define st (state-structure (new-state s csv-structure-provider)))
  (define tr (structure-tree st))
  (check-equal? (csv-record-count tr) 3)
  (check-equal? (csv-record-index-at tr 0) 0)
  (check-equal? (csv-record-index-at tr 6) 0)                 ; in the terminator
  (check-equal? (csv-record-index-at tr 7) 1)
  (check-equal? (csv-record-index-at tr 100) 2)
  (check-false (csv-record-index-at (tree-of "" csv-structure-provider) 0))
  (check-equal? (csv-field-index-at tr 1 9) 0)
  (check-equal? (csv-field-index-at tr 1 12) 0)               ; the field's end
  (check-equal? (csv-field-index-at tr 1 13) 1)
  (check-equal? (csv-field-range tr 1 0) '(7 . 12))
  (check-equal? (csv-record-next tr 1) 16)
  (check-true (csv-field-quoted? (structure-text st) 7 12))
  (check-false (csv-field-quoted? (structure-text st) 13 14))
  (check-equal? (map (lambda (n) (structure-node-kind st n)) (structure-at st 9)) '(field record document))
  (check-equal? (map (lambda (n) (structure-node-range st n)) (structure-at st 9)) '((7 . 12) (7 . 14) (0 . 19)))
  (check-equal? (length (structure-node-children st (structure-root st))) 3))

;; ---- agreement with the grid's reader ------------------------------------------------------------------

(define (term-length t) (if t (string-length t) 0))

;; The provider's tree for s with delimiter d is the grid's table for s read in that dialect.
(define (check-agrees! s d label)
  (define-values (tbl problem) (read-delimited s #:dialect (dialect d #\" 'minimal) #:header-rows 0))
  (define p (delimited-structure-provider d))
  (define tr (tree-of s p))
  (define t (string->text s))
  (check-equal? (csv-record-count tr) (table-nrows tbl) label)
  (check-equal? (csv-tree-unclosed tr) (and problem (unclosed-quote-position problem)) label)
  (for ([i (in-range (min (csv-record-count tr) (table-nrows tbl)))])
    (define r (table-row tbl i))
    (check-equal? (list (csv-record-start tr i) (csv-record-end tr i) (csv-record-terminator-length tr i))
                  (list (row-start r) (row-end r) (term-length (row-term r)))
                  (format "~a: record ~a" label i))
    (define cells (row-cells r))
    (check-equal? (csv-record-field-count tr i) (vector-length cells) (format "~a: record ~a" label i))
    (for ([c (in-vector cells)] [k (in-naturals)] #:when (< k (csv-record-field-count tr i)))
      (define rg (csv-field-range tr i k))
      (check-equal? (substring s (car rg) (cdr rg)) (car (cell-extra c)) (format "~a: ~a,~a raw" label i k))
      (check-equal? (csv-field-value t (car rg) (cdr rg)) (cdr (cell-extra c)) (format "~a: ~a,~a value" label i k)))))

;; The sniffing provider's delimiter is the grid's, for a .csv and a .tsv name.
(define (check-sniff-agrees! s label)
  (for ([ext '("csv" "tsv")])
    (check-equal? (csv-tree-delimiter (tree-of s (table-structure-provider-for-extension ext)))
                  (dialect-delimiter (sniff-dialect s ext))
                  (format "~a (~a)" label ext))))

(define corpus
  (for/list ([f (in-directory tabular-dir)]
             #:when (regexp-match? #rx"[.](csv|tsv|txt|dat)$" (path->string f)))
    (define-values (text enc note) (decode-text (file->bytes f)))
    (cons (path->string (file-name-from-path f)) text)))

(test-case "agreement with the grid's reader on the tabular corpus"
  (check-true (>= (length corpus) 10))
  (for ([c (in-list corpus)])
    (for ([d (list #\, #\tab #\; #\|)]) (check-agrees! (cdr c) d (format "~a ~s" (car c) d)))
    (check-sniff-agrees! (cdr c) (car c))))

;; ---- random texts ---------------------------------------------------------------------------------

(define atoms '("a" "bc" "12" "x y" "\"" "\"\"" "\"q\"" "\"a,b\"" "\"l\nm\"" "\"c\r\nd\"" "e\"f" ";" "|" "\t" ","))
(define terms '("\n" "\r\n" "\r"))

;; A delimited text: records of fields of atoms, delim between them, a terminator after each (the last
;; sometimes without).
(define (random-csv rng nrec delim)
  (define out (open-output-string))
  (for ([i (in-range nrec)])
    (for ([k (in-range (add1 (random 4 rng)))])
      (when (> k 0) (write-string (string delim) out))
      (for ([_ (in-range (random 3 rng))]) (write-string (list-ref atoms (random (length atoms) rng)) out)))
    (unless (and (= i (sub1 nrec)) (= 0 (random 3 rng)))
      (write-string (list-ref terms (if (= 0 (random 4 rng)) (random 3 rng) 0)) out)))
  (get-output-string out))

(test-case "agreement with the grid's sniffing past its 100 records"
  (define rng (make-rng seed))
  (for ([i (in-range 40)])
    (define d (list-ref '(#\, #\tab #\; #\|) (random 4 rng)))
    (define s (string-append (random-csv rng (+ 95 (random 40 rng)) d)
                             (random-csv rng 30 (list-ref '(#\, #\tab #\; #\|) (random 4 rng)))))
    (check-sniff-agrees! s (format "long ~a" i))))

(test-case "agreement with the grid's reader on random texts"
  (define rng (make-rng seed))
  (for ([i (in-range 400)])
    (define d (list-ref '(#\, #\tab #\; #\|) (random 4 rng)))
    (define s (random-csv rng (random 12 rng) d))
    (check-agrees! s d (format "random ~a ~s" i s))
    (check-agrees! s #\, (format "random ~a as CSV ~s" i s))
    (check-sniff-agrees! s (format "random ~a ~s" i s))))

;; ---- the property ------------------------------------------------------------------------------------

(define edit-snippets '("\"" "\"\"" "," "\t" ";" "|" "\r" "\n" "\r\n" "a" "xy" "\"p,q\"" "\"\n" "1,2\n" "" ""))

(define (random-ranges text rng)
  ;; 1 to 3 disjoint (from to insert) ranges, sorted
  (define len (string-length text))
  (define n (add1 (random 3 rng)))
  (define points (sort (for/list ([i (in-range (* 2 n))]) (random (add1 len) rng)) <))
  (for/list ([i (in-range n)])
    (define a (list-ref points (* 2 i)))
    (define b (list-ref points (add1 (* 2 i))))
    (define to (if (= 0 (random 3 rng)) (min b (+ a (add1 (random 6 rng)))) a))
    (list a to (list-ref edit-snippets (random (length edit-snippets) rng)))))

;; record i of a tree, relative to its start: its terminator and field ranges
(define (rel tr i)
  (define s (csv-record-start tr i))
  (list (csv-record-terminator-length tr i)
        (for/list ([k (in-range (csv-record-field-count tr i))])
          (define r (csv-field-range tr i k)) (cons (- (car r) s) (- (cdr r) s)))))

;; The report is sound: the records outside its changes are the old ones outside them, in order, each
;; with the same shape and its start mapped through the change; its ranges cover the changed records.
(define (check-report! old new cs label)
  (define rep (structure-last-report new))
  (define otr (structure-tree old))
  (define ntr (structure-tree new))
  (define chs (structure-report-detail rep))
  (define (outside n first count-of)
    (for/list ([i (in-range n)]
               #:unless (for/or ([c chs]) (let ([f (first c)]) (and (<= f i) (< i (+ f (count-of c)))))))
      i))
  (define kept-old (outside (csv-record-count otr) csv-change-old-first csv-change-old-count))
  (define kept-new (outside (csv-record-count ntr) csv-change-first-new csv-change-new-count))
  (unless (and (= (length kept-old) (length kept-new))
               (for/and ([o kept-old] [n kept-new])
                 (and (equal? (rel otr o) (rel ntr n))
                      (= (changes-map-pos cs (csv-record-start otr o) #:side 'after) (csv-record-start ntr n)))))
    (fail-check (format "~a: records outside the report's changes are not the old ones\nold: ~s\nnew: ~s"
                        label (text->string (structure-text old)) (text->string (structure-text new)))))
  (for ([c chs])
    (for ([i (in-range (csv-change-first-new c) (+ (csv-change-first-new c) (csv-change-new-count c)))])
      (define from (csv-record-start ntr i))
      (unless (for/or ([r (structure-report-ranges rep)]) (and (<= (car r) from) (<= (csv-record-next ntr i) (cdr r))))
        (fail-check (format "~a: changed record ~a is outside the report's ranges" label i)))))
  ;; structure-changed? #f: every old record's fields, mapped through the change, are the new one's (the
  ;; nodes; a terminator is not a node, so CRLF becoming LF is not a change of structure). A position at an
  ;; insertion maps to either side of it (text typed after a CR, before a record, joins the terminator).
  (unless (structure-report-structure-changed? rep)
    (define (maps-to? pos new-pos)
      (or (= (changes-map-pos cs pos #:side 'before) new-pos) (= (changes-map-pos cs pos #:side 'after) new-pos)))
    (unless (and (= (csv-record-count otr) (csv-record-count ntr))
                 (for/and ([i (in-range (csv-record-count otr))])
                   (and (= (csv-record-field-count otr i) (csv-record-field-count ntr i))
                        (for/and ([k (in-range (csv-record-field-count otr i))])
                          (define o (csv-field-range otr i k))
                          (define n (csv-field-range ntr i k))
                          (and (maps-to? (car o) (car n)) (maps-to? (cdr o) (cdr n)))))))
      (fail-check (format "~a: structure-changed? #f but the records are not the old ones, mapped\nold: ~s\nnew: ~s"
                          label (text->string (structure-text old)) (text->string (structure-text new)))))))

(define (check-fresh! s p label)
  (define st (state-structure s))
  (check-eq? (structure-provider st) p label)
  (define got (csv-tree-dump (structure-tree st)))
  (define want (csv-tree-dump (fresh-structure-tree p (editor-state-text s))))
  (unless (equal? got want)
    (fail-check (format "~a: tree != fresh parse (seed ~a)\ntext: ~s\ngot:  ~s\nwant: ~s"
                        label seed (editor-state-string s) got want))))

(define (start-texts rng)
  (append (list "" "a,b\n1,2\n" "\"open,\n1,2\n" "x\ty\n1\t2\r\n")
          (for/list ([d '(#\, #\tab #\;)]) (random-csv rng 8 d))
          ;; more than 100 records: the sniff window ends before the text does
          (list (random-csv rng 130 #\,) (string-append (random-csv rng 101 #\tab) (random-csv rng 20 #\,)))))

(define (run-property p name)
  (define rng (make-rng seed))
  (define texts (start-texts rng))
  (define states (list (new-state (list-ref texts 1) p)))
  (define flips 0)
  (for ([i (in-range op-count)])
    (define k (random 20 rng))
    (define s (if (= 0 (random 4 rng)) (list-ref states (random (length states) rng)) (car states)))
    (define next
      (cond
        [(= k 0) (new-state (list-ref texts (random (length texts) rng)) p)]
        [(<= k 3) (undo-transaction s)]
        [(<= k 5) (redo-transaction s)]
        [else
         (define text (editor-state-string s))
         (if (> (string-length text) 5000)
             (make-transaction s #:changes (list (list 0 (quotient (string-length text) 2) "")))
             (make-transaction s #:changes (random-ranges text rng)))]))
    (define s2 (cond [(editor-state? next) next] [next (apply-transaction s next)] [else #f]))
    (when s2
      (define label (format "~a op ~a" name i))
      (check-fresh! s2 p label)
      (when (and (transaction? next) (transaction-doc-changed? next))
        (define rep (structure-last-report (state-structure s2)))
        ;; a sniffing provider whose delimiter changed reports the whole text
        (if (eqv? (csv-tree-delimiter (structure-tree (state-structure s)))
                  (csv-tree-delimiter (structure-tree (state-structure s2))))
            (check-report! (state-structure s) (state-structure s2) (transaction-changes next) label)
            (begin
              (set! flips (add1 flips))
              (check-equal? (structure-report-ranges rep)
                          (if (> (editor-state-length s2) 0) (list (cons 0 (editor-state-length s2))) '())))))
      (set! states (take (cons s2 states) (min 12 (add1 (length states)))))))
  flips)

(test-case "a fixed delimiter: built, edited, undone, redone: always a fresh parse's tree, a sound report"
  (run-property csv-structure-provider "csv")
  (void (run-property tsv-structure-provider "tsv")))

;; Slices of the rope as small as a character: every record crosses a slice's edge (a quote's lookahead
;; for "", a CR's for LF, the retry with a larger slice).
(test-case "tiny reader slices: the same property"
  (for ([size '(1 2 7)])
    (parameterize ([csv-reader-chunk-size size])
      (void (run-property csv-structure-provider (format "csv, slices of ~a" size)))
      (void (run-property table-structure-provider (format "sniffing, slices of ~a" size))))))

(test-case "sniffing: the same, and the delimiter changes with the text as the grid's sniffing does"
  (check-true (> (run-property table-structure-provider "sniffing") 10)))   ; the delimiter did change

(test-case "a typed quote opens a field to the end of the text; closing it realigns"
  (define s0 (new-state "a,b\n1,2\n3,4\n5,6\n" csv-structure-provider))
  (define s1 (apply-transaction s0 (make-transaction s0 #:changes '((6 6 "\"")))))
  (define st1 (state-structure s1))
  (check-equal? (csv-tree-unclosed (structure-tree st1)) 6)
  (check-equal? (csv-record-count (structure-tree st1)) 2)
  (check-equal? (structure-report-detail (structure-last-report st1)) (list (csv-change 1 1 1 3)))
  (check-true (structure-report-structure-changed? (structure-last-report st1)))
  (define s2 (apply-transaction s1 (make-transaction s1 #:changes '((8 8 "\"")))))
  (check-false (csv-tree-unclosed (structure-tree (state-structure s2))))
  (check-fresh! s2 csv-structure-provider "closed")
  ;; an edit inside a field: one record rescanned, the structure the same
  (define s3 (apply-transaction s0 (make-transaction s0 #:changes '((9 9 "x")))))
  (define rep3 (structure-last-report (state-structure s3)))
  (check-equal? (structure-report-detail rep3) (list (csv-change 2 1 2 1)))
  (check-equal? (structure-report-ranges rep3) '((8 . 13)))
  (check-false (structure-report-structure-changed? rep3))
  ;; two ranges that move a comma within a record: the counts are the same, the fields are not
  (define s6 (new-state "a,b\n" csv-structure-provider))
  (define s7 (apply-transaction s6 (make-transaction s6 #:changes '((1 2 "") (3 3 ",")))))
  (check-equal? (editor-state-string s7) "ab,\n")
  (check-true (structure-report-structure-changed? (structure-last-report (state-structure s7))))
  ;; a LF typed after a lone-CR terminator joins it: the record before is rescanned
  (define s4 (new-state "a\rb\n" csv-structure-provider))
  (define s5 (apply-transaction s4 (make-transaction s4 #:changes '((2 2 "\n")))))
  (check-equal? (csv-record-terminator-length (structure-tree (state-structure s5)) 0) 2)
  (check-fresh! s5 csv-structure-provider "CR then LF"))

;; ---- by Language ---------------------------------------------------------------------------------------

(test-case "registered for table-mode; one provider per delimiter"
  (unless (find-mode 'text-mode) (register-mode! 'text-mode))
  (unless (find-mode 'table-mode) (register-mode! 'table-mode #:parent 'text-mode))
  (check-eq? (structure-provider-for 'table-mode) table-structure-provider)
  (check-eq? (delimited-structure-provider #\,) csv-structure-provider)
  (check-eq? (delimited-structure-provider #\tab) tsv-structure-provider)
  (check-eq? (table-structure-provider-for-extension "csv") table-structure-provider)
  (check-eq? (table-structure-provider-for-extension ".TSV") (table-structure-provider-for-extension "tab"))
  (check-exn exn:fail:contract? (lambda () (delimited-structure-provider #\")))
  ;; a single-column text with commas in it: ties go to the extension
  (check-equal? (csv-tree-delimiter (tree-of "a\nb\n" (table-structure-provider-for-extension "tsv"))) #\tab)
  (check-equal? (csv-tree-delimiter (tree-of "a\nb\n" table-structure-provider)) #\,))
