#lang racket/base
;; The bytes of a delimited file, and the table they hold (docs/TABULAR-MODE-DESIGN.md §3.3, tab-codec).
;; Pure: no GUI, no tab. lang-table.rkt's codec calls these two halves, and the tests do too.
;;
;;   (open-table-bytes bs path) -> a `loaded`: the table and the encoding it was read in, or why it was not
;;       made a table (kind 'binary: a NUL byte; kind 'unclosed-quote: a quote that never closes, so the
;;       file is shown as text). The text keeps its line endings as the file has them (`decode-text`, not
;;       `decode-file`, which would normalize them): the reader slices the un-normalized text.
;;   (table->file-bytes t enc) -> (values bytes text slice): what Save writes. `text` and `slice` are what
;;       `rebase-table!` takes once the bytes are on disk, so the next save of an untouched row is verbatim.
;;
;; A file with no edits comes back byte for byte: every row is its own slice and terminator, and the byte
;; order mark or UTF-16 encoding is the file's own. A file that is not valid UTF-8 is saved in the encoding
;; it was read in (Windows-1252, Latin-1), and a character that encoding lacks refuses the save with a
;; sentence (`exn:fail:rackmac-encoding`, from `encode-text`) before anything is written.
(require racket/string "fileio.rkt" "table/model.rkt" "table/delimited.rkt")
(provide (struct-out loaded) open-table-bytes table->file-bytes rebase-table! table-file-extension)

;; kind: 'table, 'binary or 'unclosed-quote. table: the table (also for 'unclosed-quote, whose last record
;; is the rest of the file), or #f for 'binary. text: the decoded text, with the file's own line endings.
;; enc: fileio.rkt's encoding symbol. note: a sentence about the encoding (or the quote), or #f.
(struct loaded (kind table text enc note) #:transparent)

;; The extension without its dot ("csv"), lower case, or #f.
(define (table-file-extension path)
  (and path
       (let ([m (regexp-match #rx"[.]([^./\\]*)$" (if (path? path) (path->string path) path))])
         (and m (string-downcase (cadr m))))))

(define (open-table-bytes bs [path #f])
  (define-values (text enc note) (decode-text bs))
  (cond
    [(eq? enc 'binary) (loaded 'binary #f text enc note)]
    [else
     (define-values (t problem) (read-delimited text #:extension (table-file-extension path)))
     (cond
       [problem
        (loaded 'unclosed-quote t text enc
                (format "A quote mark on line ~a never closes, so this file is shown as text. Fix it, then close and open the file again."
                        (unclosed-quote-line problem)))]
       [else (loaded 'table t text enc note)])]))

(define (table->file-bytes t enc)
  (define-values (text slice) (write-delimited t))
  ;; the text already holds the file's own line endings, so encode-text must not touch them
  (values (encode-text text enc "\n") text slice))

;; After the bytes were written: the table says it is the text it wrote. Not an operation: the version does
;; not change, and undo entries made before stay valid. The dialect is the table's own, as `write-delimited`
;; used it.
(define (rebase-table! t text slice)
  (define d (or (table-meta-ref t 'dialect) csv-dialect))
  (table-rebase! t (delimited-source text d) slice))
