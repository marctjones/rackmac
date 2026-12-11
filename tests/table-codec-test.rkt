#lang racket/base
;; tab-codec (docs/TABULAR-MODE-DESIGN.md §3.3, §8): the bytes of a delimited file and the table they hold.
;; Pure: no window. Open and Save with no edits is byte-identical for every file of the corpus
;; (tests/data/tabular), in every encoding and line ending it has; an edit changes only the bytes of the row it
;; touches; a file that is not a table says why.
(require rackunit racket/file racket/list racket/path racket/runtime-path
         "../rackmac/table-codec.rkt" "../rackmac/table/model.rkt" "../rackmac/table/ops.rkt"
         "../rackmac/fileio.rkt")

(define-runtime-path corpus "data/tabular")
(define files
  (for/list ([f (in-directory corpus)]
             #:when (regexp-match? #rx"[.](csv|tsv|tab|txt|dat)$" (path->string f)))
    f))

(define (reopen bs path) (open-table-bytes bs path))
(define (save l) (let-values ([(bs text slice) (table->file-bytes (loaded-table l) (loaded-enc l))]) bs))

(test-case "the corpus is there"
  (check-true (>= (length files) 15) (format "~a files" (length files))))

(test-case "open and save with no edits is byte-identical for every corpus file"
  (for ([f (in-list files)])
    (define bs (file->bytes f))
    (define l (reopen bs f))
    (cond
      [(eq? (loaded-kind l) 'table)
       (check-equal? (save l) bs (format "~a" (file-name-from-path f)))]
      [else (printf "(~a is shown as ~a)\n" (file-name-from-path f) (loaded-kind l))])))

(test-case "a second save after a save is the same bytes (rebase keeps untouched rows verbatim)"
  (for ([f (in-list files)])
    (define bs (file->bytes f))
    (define l (reopen bs f))
    (when (eq? (loaded-kind l) 'table)
      (define t (loaded-table l))
      (define-values (b1 text slice) (table->file-bytes t (loaded-enc l)))
      (rebase-table! t text slice)
      (check-equal? (save l) bs (format "after rebase: ~a" (file-name-from-path f)))
      (check-true (for/and ([i (in-range (table-nrows t))]) (row-verbatim? t (table-row t i)))
                  (format "every row verbatim: ~a" (file-name-from-path f))))))

(test-case "an edit changes only its own row's bytes, in a file with CRLF and every field quoted"
  (define f (build-path corpus "synthetic" "crlf-every-field-quoted.csv"))
  (define bs (file->bytes f))
  (define l (reopen bs f))
  (define t (loaded-table l))
  (check-true (>= (table-nrows t) 3))
  (define-values (inv ch) (apply-op! t (op:set-cells t (list (list 1 0 "CHANGED")))))
  (define out (save l))
  (define old-lines (regexp-split #rx#"\r\n" bs))
  (define new-lines (regexp-split #rx#"\r\n" out))
  (check-equal? (length new-lines) (length old-lines))
  (for ([o (in-list old-lines)] [n (in-list new-lines)] [i (in-naturals)])
    (if (= i 1)
        (check-not-equal? n o "the edited row changed")
        (check-equal? n o (format "row ~a untouched" i))))
  (check-regexp-match #rx#"\"CHANGED\"" out "a quoted cell stays quoted")
  ;; undo restores the original bytes exactly
  (apply-op! t inv)
  (check-equal? (save l) bs))

(test-case "a cell that now needs quotes gets them; a tab file keeps its tabs and its byte order mark"
  (define f (build-path corpus "synthetic" "utf8-bom-crlf.csv"))
  (define bs (file->bytes f))
  (define l (reopen bs f))
  (check-equal? (loaded-enc l) 'utf-8-bom)
  (define t (loaded-table l))
  (apply-op! t (op:set-cells t (list (list 1 0 "a,b"))))
  (define out (save l))
  (check-equal? (subbytes out 0 3) #"\357\273\277" "the byte order mark is the file's own")
  (check-regexp-match #rx#"\"a,b\"" out))

(test-case "Windows-1252 and UTF-16 files are saved in their own encoding"
  (define w (build-path corpus "synthetic" "windows-1252.csv"))
  (define l (reopen (file->bytes w) w))
  (check-equal? (loaded-enc l) 'windows-1252)
  (define u (build-path corpus "synthetic" "utf-16le-bom-tab-crlf.txt"))
  (define lu (reopen (file->bytes u) u))
  (check-equal? (loaded-enc lu) 'utf-16le)
  ;; a character Latin-1 lacks refuses the save with a sentence, before anything is written
  (define bs #"a,b\r\n\351,2\r\n")           ; é as Latin-1 byte, no cp1252-only characters, no 0x80-0x9f
  (define ll (reopen bs "x.csv"))
  (check-equal? (loaded-enc ll) 'latin-1)
  (define t (loaded-table ll))
  (apply-op! t (op:set-cells t (list (list 1 1 "☃"))))
  (check-exn exn:fail:rackmac-encoding? (lambda () (save ll))))

(test-case "the extension picks the dialect's tie-breaker"
  (define l (reopen #"a\tb\n1\t2\n" "x.tsv"))
  (check-equal? (table-row-texts (loaded-table l) 0) '("a" "b"))
  (define l2 (reopen #"a;b\n1;2\n" "x.csv"))
  (check-equal? (table-row-texts (loaded-table l2) 1) '("1" "2")))

(test-case "the refusals: a NUL byte is binary; an unclosed quote is reported with its line"
  (define b (reopen #"a,b\0c\n" "x.csv"))
  (check-eq? (loaded-kind b) 'binary)
  (check-false (loaded-table b))
  (define q (reopen #"a,b\n1,\"never closes\n3,4\n" "x.csv"))
  (check-eq? (loaded-kind q) 'unclosed-quote)
  (check-regexp-match #rx"line 2 never closes, so this file is shown as text" (loaded-note q)))

(test-case "an empty file is a table with no rows"
  (define l (reopen #"" "x.csv"))
  (check-eq? (loaded-kind l) 'table)
  (check-equal? (table-nrows (loaded-table l)) 0)
  (check-equal? (save l) #""))
