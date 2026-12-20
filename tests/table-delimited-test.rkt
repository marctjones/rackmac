#lang racket/base
;; table/delimited.rkt (docs/TABULAR-MODE-DESIGN.md §2.3, §3.3, §3.1): CSV, TSV and their kin on the table
;; model. Every fixture of tests/data/tabular/ must come back byte for byte through decode, read, write and
;; encode; edits keep what they did not touch; a rebase makes the next save verbatim; malformed input is
;; reported, never raised.
(require rackunit racket/list racket/file racket/string racket/runtime-path
         "../rackmac/fileio.rkt" "../rackmac/table/model.rkt" "../rackmac/table/ops.rkt"
         "../rackmac/ext/tables/delimited.rkt")

(define-runtime-path data "data/tabular")

(define (read-text bs ext)
  (define-values (text enc note) (decode-text bs))
  (define-values (t problem) (read-delimited text #:extension ext))
  (values t problem enc text))

(define (save-text t) (table->delimited-text t))
(define (rt str [ext "csv"]) (define-values (t p) (read-delimited str #:extension ext)) (save-text t))

(define (fixtures dir)
  (for/list ([p (in-list (directory-list (build-path data dir) #:build? #t))]
             #:when (regexp-match? #rx"[.](csv|tsv|dat|txt)$" (path->string p)))
    p))

;; ---- byte-exact round trips ------------------------------------------------------------------------

(test-case "every fixture of tests/data/tabular/ comes back byte for byte, untouched"
  (define files (append (fixtures "synthetic") (fixtures "real")))
  (check-true (>= (length files) 16))
  (for ([p (in-list files)])
    (define bs (file->bytes p))
    (define ext (let ([m (regexp-match #rx"[.]([a-z]+)$" (path->string p))]) (cadr m)))
    (define-values (t problem enc text) (read-text bs ext))
    (unless (eq? enc 'binary)
      (check-false problem (path->string p))
      (check-equal? (encode-text (save-text t) enc "\n") bs (path->string p)))))

(test-case "§3.1's one failing row: CRLF between records and a bare LF inside a quoted cell"
  (define s "ID,Note,Status\r\nPRIV-001,\"first line\nsecond line\",Open\r\nPRIV-002,plain,Closed\r\n")
  (define-values (t p) (read-delimited s))
  (check-equal? (table-row-texts t 1) '("PRIV-001" "first line\nsecond line" "Open"))
  (check-equal? (map row-term (for/list ([i 3]) (table-row t i))) '("\r\n" "\r\n" "\r\n"))
  (check-equal? (save-text t) s)
  (check-equal? (table-meta-ref t 'cell-eol) "\n")
  (check-equal? (table-meta-ref t 'eol) "\r\n"))

(test-case "a file that mixes LF, CRLF and CR line by line round-trips, and keeps its last line's ending"
  (for ([s (in-list '("a,b\nc,d\r\ne,f\rg,h" "a,b\nc,d\r\ne,f\rg,h\n" "a\r\n\r\nb\n\n" "a,b\r\"x\r\ny\",z\n"))])
    (check-equal? (rt s) s s)))

(test-case "the Numbers shape: CRLF records, no final line ending, a tab and a comma in cells"
  (define s (file->string (build-path data "real" "numbers-synthetic.csv")))
  (define-values (t p) (read-delimited s))
  (check-equal? (table-meta-ref t 'final-eol) "")
  (check-false (row-term (table-row t (sub1 (table-nrows t)))))
  (check-equal? (save-text t) s))

(test-case "the ends of a file: empty, one record, trailing blank lines, only line breaks"
  (for ([s (in-list '("" "a" "a\n" "a,b" "\n" "\n\n" "a\n\n\n" ",\n," ",,,\n"))])
    (check-equal? (rt s) s (format "~s" s))))

;; ---- sniffing --------------------------------------------------------------------------------------

(define (dia s [ext #f]) (sniff-dialect s ext))

(test-case "the delimiter is the character that occurs the same number of times on most records"
  (check-equal? (dialect-delimiter (dia "a,b,c\n1,2,3\n4,5,6\n")) #\,)
  (check-equal? (dialect-delimiter (dia "a;b;c\n1,5;2;3\n4;5,5;6\n")) #\;)
  (check-equal? (dialect-delimiter (dia "a\tb\tc\n1\t2\t3\n")) #\tab)
  (check-equal? (dialect-delimiter (dia "a|b|c\n1|2|3\n")) #\|)
  (check-equal? (dialect-delimiter (dia "Betrag;Datum\n1234,50;17.10.2026\n99,00;01.11.2026\n")) #\;)
  ;; a delimiter inside quotes does not count
  (check-equal? (dialect-delimiter (dia "\"a;b;c;d\",x\n\"e;f;g\",y\n")) #\,))

(test-case "the extension decides a tie and an empty or one-column file"
  (check-equal? (dialect-delimiter (dia "abc\ndef\n" "tsv")) #\tab)
  (check-equal? (dialect-delimiter (dia "abc\ndef\n" "csv")) #\,)
  (check-equal? (dialect-delimiter (dia "abc\ndef\n")) #\,)
  (check-equal? (dialect-delimiter (dia "" "tab")) #\tab)
  (check-equal? (dialect-delimiter (dia "a,b\tc\n1,2\t3\n" "tsv")) #\tab)
  (check-equal? (dialect-delimiter (dia "a,b\tc\n1,2\t3\n" "csv")) #\,))

(test-case "the quoting style is read from how the first records were written"
  (check-eq? (dialect-style (dia "ID,Matter\n1,\"Acme, Inc.\"\n")) 'minimal)
  (check-eq? (dialect-style (dia "a,b\n1,2\n")) 'minimal)
  (check-eq? (dialect-style (dia "\"a\",\"b\"\r\n\"1\",\"2\"\r\n")) 'all)
  (check-eq? (dialect-style (dia "\"name\",\"age\"\n\"Ann\",31\n\"Bob\",42\n")) 'text)
  (check-eq? (dialect-style (dia "a,\"b\"\n\"1\",2\n")) 'mixed))

;; ---- cells -----------------------------------------------------------------------------------------

(test-case "cells decode: quotes off, doubled quotes read as one, spaces kept, tokens remembered"
  (define-values (t p) (read-delimited "a, b,\"say \"\"hi\"\"\",\"x,y\",\n"))
  (check-equal? (table-row-texts t 0) '("a" " b" "say \"hi\"" "x,y" ""))
  (check-equal? (cell-extra (table-cell t 0 2)) (cons "\"say \"\"hi\"\"\"" "say \"hi\""))
  (check-equal? (cell-extra (table-cell t 0 1)) (cons " b" " b")))

(test-case "a quote in the middle of a field is an ordinary character; text after a closing quote is kept"
  (define-values (t p) (read-delimited "5\" pipe,\"ab\"cd,x\n"))
  (check-false p)
  (check-equal? (table-row-texts t 0) '("5\" pipe" "abcd" "x")))

(test-case "a ragged file is as wide as its widest record, and a short row reads empty"
  (define-values (t p) (read-delimited (file->string (build-path data "synthetic" "ragged-rows.csv"))))
  (check-equal? (table-ncols t) 4)
  (check-equal? (table-texts t) '(("a" "b" "c" "") ("1" "2" "" "") ("3" "4" "5" "6") ("7" "8" "" ""))))

(test-case "leading zeros and long ids stay text"
  (define-values (t p) (read-delimited (file->string (build-path data "synthetic" "leading-zeros-long-ids.csv"))))
  (check-equal? (table-row-texts t 1) '("007" "ABC0000000123" "1-2"))
  (check-equal? (table-row-texts t 2) '("00123" "12345678901234567890" "3-4")))

(test-case "the table is a header and rows, with the dialect and line endings kept in its meta"
  (define-values (t p) (read-delimited "a;b\r\n1;2\r\n" #:extension "csv"))
  (check-equal? (table-header-rows t) 1)
  (check-equal? (dialect-delimiter (table-meta-ref t 'dialect)) #\;)
  (check-equal? (table-meta-ref t 'eol) "\r\n")
  (check-equal? (table-meta-ref t 'final-eol) "\r\n")
  (define-values (e p2) (read-delimited ""))
  (check-equal? (table-nrows e) 0)
  (check-equal? (table-header-rows e) 0))

;; ---- writing by provenance -------------------------------------------------------------------------

(define (edit! t . entries)
  (apply-op! t (op:set-cells t entries))
  t)

(test-case "an edited cell is written as the old one was: quoted stays quoted, plain stays plain"
  (define s "a,\"b\",c\r\n1,\"2\",3\r\n")
  (define-values (t p) (read-delimited s))
  (edit! t '(1 1 "two") '(1 0 "one"))
  (check-equal? (save-text t) "a,\"b\",c\r\none,\"two\",3\r\n"))

(test-case "an edit makes the row's other cells keep their tokens, spacing and quoting"
  (define s "x, y ,\"q\"\"z\",w\n")
  (define-values (t p) (read-delimited s))
  (edit! t '(0 3 "W"))
  (check-equal? (save-text t) "x, y ,\"q\"\"z\",W\n"))

(test-case "a cell that now needs quotes gets them, with doubled quotes and the file's cell line ending"
  (define-values (t p) (read-delimited "a,b\r\n1,2\r\n"))
  (edit! t '(1 0 "x,y") '(1 1 "say \"hi\"\nthere"))
  (check-equal? (save-text t) "a,b\r\n\"x,y\",\"say \"\"hi\"\"\r\nthere\"\r\n")
  (define-values (u q) (read-delimited "a,b\r\n\"p\nq\",2\r\n"))
  (edit! u '(1 1 "l1\nl2"))
  (check-equal? (save-text u) "a,b\r\n\"p\nq\",\"l1\nl2\"\r\n"))

(test-case "new cells follow the file's quoting style"
  (define-values (t p) (read-delimited "\"a\",\"b\"\n\"1\",\"2\"\n"))
  (edit! t '(1 0 "x"))
  (check-equal? (save-text t) "\"a\",\"b\"\n\"x\",\"2\"\n")
  (define-values (u q) (read-delimited "\"name\",\"age\"\n\"Ann\",31\n"))
  (define-values (inv ch) (apply-op! u (op:insert-rows u 2 1 #:texts '(("Bob" "42")))))
  (check-equal? (save-text u) "\"name\",\"age\"\n\"Ann\",31\n\"Bob\",42\n"))

(test-case "untouched rows stay verbatim through a sort and a move, and the last row's ending stays"
  (define s "k,v\r\n b ,\"2\"\r\nc,3\r\n\"a\", 1\r\nd,4")
  (define-values (t p) (read-delimited s))
  (apply-op! t (op:sort-rows t '((0 ascending))))
  (check-equal? (save-text t) "k,v\r\n b ,\"2\"\r\n\"a\", 1\r\nc,3\r\nd,4")
  (apply-op! t (op:move-rows t 4 1 1))
  (check-equal? (save-text t) "k,v\r\nd,4\r\n b ,\"2\"\r\n\"a\", 1\r\nc,3"))

(test-case "a new row takes the table's majority ending; the last row takes the table's final one"
  (define-values (t p) (read-delimited "a,b\r\nc,d\r\ne,f\n"))
  (apply-op! t (op:insert-rows t 3 1 #:texts '(("g" "h"))))
  ;; the old last row keeps its own "\n"; the new row, last now, takes the table's final ending
  (check-equal? (save-text t) "a,b\r\nc,d\r\ne,f\ng,h\n")
  (define-values (u q) (read-delimited "a,b\r\nc,d"))
  (apply-op! u (op:insert-rows u 2 1 #:texts '(("e" "f"))))
  (check-equal? (save-text u) "a,b\r\nc,d\r\ne,f"))

(test-case "a ragged row is not padded unless it is edited into it"
  (define-values (t p) (read-delimited "a,b,c\n1,2\n3\n"))
  (edit! t '(1 0 "9"))
  (check-equal? (save-text t) "a,b,c\n9,2\n3\n")
  (edit! t '(2 2 "z"))
  (check-equal? (save-text t) "a,b,c\n9,2\n3,,z\n"))

(test-case "a column added and a cell filled in it is written; untouched rows get the delimiter"
  (define-values (t p) (read-delimited "a,b\n1,2\n"))
  (apply-op! t (op:insert-columns t 2 1))
  (edit! t '(1 2 "x"))
  (check-equal? (save-text t) "a,b,\n1,2,x\n"))

(test-case "a deleted column leaves every row without it, and undo brings the file back"
  (define s "a,b,c\r\n1,\"2\",3\r\n")
  (define-values (t p) (read-delimited s))
  (define-values (inv ch) (apply-op! t (op:delete-columns t 1 1)))
  (check-equal? (save-text t) "a,c\r\n1,3\r\n")
  (apply-op! t inv)
  (check-equal? (save-text t) s))

(test-case "writing in another dialect writes every cell fresh"
  (define-values (t p) (read-delimited "a,b\n1,\"x,y\"\n"))
  (check-equal? (table->delimited-text t #:dialect tsv-dialect) "a\tb\n1\tx,y\n")
  (check-equal? (table->delimited-text t #:dialect (dialect #\; #\" 'all)) "\"a\";\"b\"\n\"1\";\"x,y\"\n")
  (check-equal? (save-text t) "a,b\n1,\"x,y\"\n"))

(test-case "the slices a write reports make the next save of untouched rows verbatim, after a rebase"
  (define-values (t p) (read-delimited "a, b\n1,\"2\"\n x ,y"))
  (edit! t '(1 0 "z"))
  (define-values (text slice) (write-delimited t))
  (check-equal? text "a, b\nz,\"2\"\n x ,y")
  (check-equal? (call-with-values (lambda () (slice 2)) list) (list 11 16 #f))
  (define before (table-content t))
  (table-rebase! t (source text (source-parse (row-src (table-row t 0))) (source-tag (row-src (table-row t 0)))) slice)
  (check-equal? (table-content t) before)
  (for ([i 3]) (check-true (row-verbatim? t (table-row t i))))
  (check-equal? (save-text t) text)
  (check-equal? (substring (source-text (row-src (table-row t 1))) (row-start (table-row t 1)) (row-end (table-row t 1)))
                "z,\"2\""))

;; ---- malformed input -------------------------------------------------------------------------------

(test-case "an unclosed quote is reported with its line, and the table is still made"
  (define s "a,b\n1,2\n3,\"never closes\n5,6\n")
  (define-values (t p) (read-delimited s))
  (check-true (unclosed-quote? p))
  (check-equal? (unclosed-quote-line p) 3)
  (check-equal? (unclosed-quote-position p) (sub1 (string-length "a,b\n1,2\n3,\"")))
  (check-equal? (table-nrows t) 3)
  (check-equal? (save-text t) s)
  (define-values (u q) (read-delimited "\"open"))
  (check-equal? (unclosed-quote-line q) 1)
  (define-values (v r) (read-delimited "a\r\nb\r\n\"c\r\nd"))
  (check-equal? (unclosed-quote-line r) 3)
  (define-values (w r2) (read-delimited "a\rb\r\"c"))
  (check-equal? (unclosed-quote-line r2) 3))

(test-case "a quote that closes at the very end is not a problem"
  (define-values (t p) (read-delimited "a,\"b\"\n\"c\",\"d\""))
  (check-false p)
  (check-equal? (table-texts t) '(("a" "b") ("c" "d"))))

(test-case "random bytes never raise, and read then write is the identity on the text"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng])
    (random-seed 7)
    (define alphabet (string->list "ab ,;\t|\"\"\n\r\n01é"))
    (for ([_ (in-range 600)])
      (define s (list->string (for/list ([i (in-range (random 40))]) (list-ref alphabet (random (length alphabet))))))
      (for ([ext '("csv" "tsv")])
        (define-values (t p) (read-delimited s #:extension ext))
        (check-equal? (save-text t) s (format "~s" s))
        (check-equal? (table-problems t) '())))))

;; ---- random tables in every dialect ----------------------------------------------------------------

(define cell-pool '("" "a" "b c" "x,y" "q\"r" "line\nbreak" "1" "007" " pad " "semi;colon" "tab\there" "pipe|bar" "é"))

(test-case "random tables written in every dialect read back as the same texts"
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 11)
    (for* ([d (list csv-dialect tsv-dialect (dialect #\; #\" 'all) (dialect #\| #\" 'text) (dialect #\, #\" 'mixed))]
           [trial (in-range 40)])
      (define nr (add1 (random 6)))
      (define nc (add1 (random 4)))
      (define rows (for/list ([r nr]) (for/list ([c nc]) (list-ref cell-pool (random (length cell-pool))))))
      (define t (make-table #:rows (for/list ([r rows]) (for/vector ([s r]) (make-cell s)))
                            #:columns nc #:header-rows 1))
      (define text (table->delimited-text t #:dialect d))
      (define-values (u p) (read-delimited text #:dialect d))
      (check-false p (format "~s ~s" d text))
      ;; a lone empty cell is a blank line, which reads back as one empty cell: same texts
      (check-equal? (table-texts u) rows (format "~s ~s" d text))
      (check-equal? (save-text u) text))))

(test-case "random edits to a read table never change a row they did not touch, and the result reads back"
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 13)
    (define base "id,note,status\r\n1,\"a, b\",Open\r\n 2 ,plain,\"Closed\"\r\n3,\"x\ny\",Open\r\n")
    (for ([trial (in-range 60)])
      (define-values (t p) (read-delimited base))
      (define r (add1 (random 3)))
      (define c (random 3))
      (define v (list-ref cell-pool (random (length cell-pool))))
      (edit! t (list r c v))
      (define out (save-text t))
      (define-values (u q) (read-delimited out))
      (check-equal? (table-texts u) (table-texts t) (format "~s" out))
      ;; the untouched records are still exactly as they were
      (for ([i (in-list '(0 1 2 3))] #:unless (= i r))
        (define a (table-row t i))
        (check-true (string-contains? out (substring base (row-start a) (row-end a))))))))

;; ---- speed -----------------------------------------------------------------------------------------

(test-case "a scan of 100,000 records is fast (design budget 50 ms; the test allows 3x for a loaded CI)"
  (define text
    (let ([o (open-output-string)])
      (for ([i (in-range 100000)])
        (fprintf o "~a,\"Matter ~a, Inc.\",Open,2026-10-17\r\n" i i))
      (get-output-string o)))
  (define d csv-dialect)
  (collect-garbage)
  (define best
    (for/fold ([best +inf.0]) ([k 3])
      (define t0 (current-inexact-milliseconds))
      (define-values (tb pb) (read-delimited text #:dialect d))
      (check-equal? (table-nrows tb) 100000)
      (min best (- (current-inexact-milliseconds) t0))))
  (check-true (< best 150.0) (format "scan took ~a ms" best)))
