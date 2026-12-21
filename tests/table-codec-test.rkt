#lang racket/base
;; tab-codec since D5b (the old 2026-12-13 plan §2.3; TEXT-ENGINE-DESIGN §4.5, "View over text"): the bytes of a
;; delimited file are decoded to its text, which the document holds as it is, and written back from it.
;; Open and Save with no edits is byte-identical for every file of the corpus (tests/data/tabular), in every
;; encoding and line ending it has; an edit changes only the characters of the field it touches; a file that
;; is not a table says why. No window: a stand-in tab.
(require "no-front.rkt")
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file racket/list racket/path racket/runtime-path
         "../rackmac/ext/tables/table-codec.rkt" "../rackmac/ext/tables/table-document.rkt" "../rackmac/fileio.rkt"
         "../rackmac/text-lib.rkt" "../rackmac/ext/tables/csv-structure.rkt"
         (only-in "../rackmac/text-engine/structure.rkt" structure-tree state-structure))

(define-runtime-path corpus "data/tabular")
(define files
  (for/list ([f (in-directory corpus)]
             #:when (regexp-match? #rx"[.](csv|tsv|tab|txt|dat)$" (path->string f)))
    f))

(define stub-tab%
  (class object%
    (super-new)
    (define modified? #f)
    (define/public (read-only-reason) #f)
    (define/public (set-modified m) (set! modified? m))
    (define/public (is-modified?) modified?)
    (define/public (get-path) #f)))

;; What lang-table.rkt's load half does, without a tab: the document, or a symbol for why there is none.
(define (open-doc bs path)
  (define-values (text enc note) (decode-table-bytes bs))
  (cond
    [(eq? enc 'binary) 'binary]
    [(string=? text "") 'empty]
    [else
     (define d (new table-document% [tab (new stub-tab%)] [text text] [enc enc]
                    [extension (table-file-extension path)]))
     (if (send d unclosed-quote-position) 'unclosed-quote d)]))

;; The byte ranges where a and b differ: (values common-prefix-length common-suffix-length).
(define (diff-span a b)
  (define n (min (bytes-length a) (bytes-length b)))
  (define pre (let loop ([i 0]) (if (and (< i n) (= (bytes-ref a i) (bytes-ref b i))) (loop (add1 i)) i)))
  (define suf (let loop ([j 0]) (if (and (< j (- n pre))
                                         (= (bytes-ref a (- (bytes-length a) j 1)) (bytes-ref b (- (bytes-length b) j 1))))
                                    (loop (add1 j)) j)))
  (values pre suf))

(define (structure-tree-of d) (structure-tree (state-structure (send d get-state))))
;; The bytes of a prefix of the text, as the file's encoding writes them (a byte order mark first).
(define (encode-for d s)
  (define enc (send d file-encoding))
  (encode-text s enc "\n"))

(test-case "the corpus is there"
  (check-true (>= (length files) 15) (format "~a files" (length files))))

(test-case "open and save with no edits is byte-identical for every corpus file"
  (for ([f (in-list files)])
    (define bs (file->bytes f))
    (define d (open-doc bs f))
    (cond
      [(object? d) (check-equal? (send d file-bytes) bs (format "~a" (file-name-from-path f)))]
      [else (printf "(~a is shown as ~a)\n" (file-name-from-path f) d)])))

(test-case "an edit changes only its field's bytes in every corpus file, and undo gives the file back"
  (for ([f (in-list files)])
    (define bs (file->bytes f))
    (define d (open-doc bs f))
    (when (and (object? d) (> (send d nrows) 1))
      (define name (format "~a" (file-name-from-path f)))
      (define tr (structure-tree-of d))
      (define r (quotient (send d nrows) 2))
      (define field (csv-field-range tr r 0))
      (check-true (send d set-cell-text! r 0 "CHANGED") name)
      (define out (send d file-bytes))
      ;; the characters before and after the field are the file's own
      (define text (send d document-text))
      (define before-field (substring text 0 (car field)))
      (check-true (regexp-match? #rx"^(\"CHANGED\"|CHANGED)" (substring text (car field))) name)
      (define-values (pre suf) (diff-span bs out))
      (check-true (>= pre (bytes-length (encode-for d before-field))) (format "~a: nothing before the field changed" name))
      (send d undo)
      (check-equal? (send d file-bytes) bs (format "~a: undo" name)))))


(test-case "an edit changes only its own row's bytes, in a file with CRLF and every field quoted"
  (define f (build-path corpus "synthetic" "crlf-every-field-quoted.csv"))
  (define bs (file->bytes f))
  (define d (open-doc bs f))
  (check-true (>= (send d nrows) 3))
  (send d set-cell-text! 1 0 "CHANGED")
  (define out (send d file-bytes))
  (define old-lines (regexp-split #rx#"\r\n" bs))
  (define new-lines (regexp-split #rx#"\r\n" out))
  (check-equal? (length new-lines) (length old-lines))
  (for ([o (in-list old-lines)] [n (in-list new-lines)] [i (in-naturals)])
    (if (= i 1)
        (check-not-equal? n o "the edited row changed")
        (check-equal? n o (format "row ~a untouched" i))))
  (check-regexp-match #rx#"\"CHANGED\"" out "a quoted cell stays quoted")
  (send d undo)
  (check-equal? (send d file-bytes) bs))

(test-case "a cell that now needs quotes gets them; the byte order mark is the file's own"
  (define f (build-path corpus "synthetic" "utf8-bom-crlf.csv"))
  (define bs (file->bytes f))
  (define d (open-doc bs f))
  (check-equal? (send d file-encoding) 'utf-8-bom)
  (send d set-cell-text! 1 0 "a,b")
  (define out (send d file-bytes))
  (check-equal? (subbytes out 0 3) #"\357\273\277")
  (check-regexp-match #rx#"\"a,b\"" out)
  (check-equal? (send d cell-text 1 0) "a,b"))

(test-case "a line break inside a cell is written as the file's own line ending, quoted, and read back"
  (define d (open-doc #"a,b\r\n1,2\r\n" "x.csv"))
  (send d set-cell-text! 1 0 "two\nlines")
  (check-equal? (send d file-bytes) #"a,b\r\n\"two\r\nlines\",2\r\n")
  (check-equal? (send d cell-text 1 0) "two\nlines")
  (check-equal? (send d nrows) 2))

(test-case "Windows-1252 and UTF-16 files are saved in their own encoding"
  (define w (build-path corpus "synthetic" "windows-1252.csv"))
  (define dw (open-doc (file->bytes w) w))
  (check-equal? (send dw file-encoding) 'windows-1252)
  (check-equal? (send dw file-bytes) (file->bytes w))
  (define u (build-path corpus "synthetic" "utf-16le-bom-tab-crlf.txt"))
  (define du (open-doc (file->bytes u) u))
  (check-equal? (send du file-encoding) 'utf-16le)
  ;; a character Latin-1 lacks refuses the save with a sentence, before anything is written
  (define dl (open-doc #"a,b\r\n\351,2\r\n" "x.csv"))   ; é as a Latin-1 byte
  (check-equal? (send dl file-encoding) 'latin-1)
  (send dl set-cell-text! 1 1 "☃")
  (check-exn exn:fail:rackmac-encoding? (lambda () (send dl file-bytes))))

(test-case "the extension picks the delimiter's tie-breaker, and a one-column .tsv grows with tabs"
  (define d (open-doc #"a\tb\n1\t2\n" "x.tsv"))
  (check-equal? (list (send d cell-text 0 0) (send d cell-text 0 1)) '("a" "b"))
  (define d2 (open-doc #"a;b\n1;2\n" "x.csv"))
  (check-equal? (list (send d2 cell-text 1 0) (send d2 cell-text 1 1)) '("1" "2"))
  (define one (open-doc #"Name\nAcme\n" "x.tsv"))
  (send one select-cell! 0 0)
  (send one insert-columns! 'right)
  (check-equal? (send one file-bytes) #"Name\t\nAcme\t\n")
  (define one-csv (open-doc #"Name\nAcme\n" "x.csv"))
  (send one-csv select-cell! 0 0)
  (send one-csv insert-columns! 'right)
  (check-equal? (send one-csv file-bytes) #"Name,\nAcme,\n"))

(test-case "the refusals: a NUL byte is binary; an unclosed quote is reported with its line; empty is text"
  (check-eq? (open-doc #"a,b\0c\n" "x.csv") 'binary)
  (check-eq? (open-doc #"a,b\n1,\"never closes\n3,4\n" "x.csv") 'unclosed-quote)
  (define-values (text enc note) (decode-table-bytes #"a,b\n1,\"never closes\n3,4\n"))
  (define d (new table-document% [tab (new stub-tab%)] [text text] [extension "csv"]))
  (check-regexp-match #rx"line 2 never closes, so this file is shown as text" (send d unclosed-quote-sentence))
  (check-eq? (open-doc #"" "x.csv") 'empty))

;; ---- the edits, as replacements on the text -------------------------------------------------------

(define (edit-of str f)
  (define t (string->text str))
  (define tr (parse-csv-tree t #f "csv"))
  (f t tr (table-dialect-of t tr)))

(test-case "a cell edit is one replacement of that field's characters"
  (check-equal? (edit-of "a,b\n1,2\n" (lambda (t tr d) (set-cells-edit t tr d (list (list 1 1 "20")))))
                (list (list 6 7 "20")))
  (check-equal? (edit-of "a,b\n1,2\n" (lambda (t tr d) (set-cells-edit t tr d (list (list 1 1 "2")))))
                '() "an unchanged cell is no edit")
  (check-equal? (edit-of "a,b,c\n1\n" (lambda (t tr d) (set-cells-edit t tr d (list (list 1 2 "x")))))
                (list (list 6 7 "1,,x")) "a cell past a short record's end rewrites that record only"))

(test-case "rows keep their bytes and the line endings stay where they were"
  (define mixed "h1,h2\r\nb,\"2\"\nc,3\r\n")
  (check-equal? (edit-of mixed (lambda (t tr d) (move-rows-edit t tr d 1 1 2)))
                (list (list 7 (string-length mixed) "c,3\nb,\"2\"\r\n")))
  (check-equal? (edit-of "a\nb\nc" (lambda (t tr d) (delete-rows-edit t tr d 2 1)))
                (list (list 3 5 "")) "the last row of a file with no final line ending: the one before loses its own")
  (check-equal? (edit-of "a\nb" (lambda (t tr d) (insert-rows-edit t tr d 2 1 1)))
                (list (list 3 3 "\n")) "appending after a last line with no ending: still none at the end"))

(test-case "sorting is natural, blank cells last, header kept; an unchanged order is no edit"
  (define s "n\n10\n\n9\n100\n")
  (check-equal? (edit-of s (lambda (t tr d) (sort-rows-edit t tr d 1 0 #t)))
                (list (list 2 (string-length s) "9\n10\n100\n\n")))
  (check-equal? (edit-of "n\n1\n2\n" (lambda (t tr d) (sort-rows-edit t tr d 1 0 #t))) '()))

(test-case "Replace on a range of the text is trimmed to what differs"
  (check-equal? (edit-of "a,Open\nb,Open\n" (lambda (t tr d) (replace-range-edit t 0 14 "a,Shut\nb,Open\n")))
                (list (list 2 6 "Shut"))))
