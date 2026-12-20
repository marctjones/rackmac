#lang racket/base
;; The CSV, TSV and semicolon formats of table/formats.rkt's registry (docs/TABULAR-MODE-DESIGN.md §3.2), on the
;; delimited reader and writer: registered when the Tables extension loads, taken out again when it unloads (owner
;; undo), so a Rackmac without Tables has no delimited format and Save As / Export do not offer one.
(require racket/list
         "../../table/model.rkt" "../../table/ops.rkt" "../../table/delimited.rkt" "../../table/formats.rkt")

(define (delimited-reader d0)
  (lambda (text ext)
    (define-values (t p) (read-delimited text #:extension ext #:dialect (and d0 d0)))
    (values t (and p (unclosed-quote-message p)))))

(define (unclosed-quote-message p)
  (format "A quote mark on line ~a never closes, so this file is shown as text. Fix it, then choose Show as Table."
          (add-commas (unclosed-quote-line p))))

(define (add-commas n)
  (let loop ([s (number->string n)])
    (if (> (string-length s) 3)
        (string-append (loop (substring s 0 (- (string-length s) 3))) "," (substring s (- (string-length s) 3)))
        s)))

;; The dialect to write in. `own?`: may the table's own dialect stand (CSV keeps a semicolon file's semicolons).
(define (dialect-for t delim own-ok?)
  (define own (table-meta-ref t 'dialect))
  (cond [(and own (own-ok? (dialect-delimiter own))) own]
        [own (dialect delim (dialect-quote own) (dialect-style own))]
        [else (dialect delim #\" 'minimal)]))

(define (delimited-writer delim own-ok?)
  (lambda (t) (write-delimited t #:dialect (dialect-for t delim own-ok?))))

(define (delimited-rebase delim own-ok?)
  (lambda (t text slice)
    (define own (table-meta-ref t 'dialect))
    (define d (dialect-for t delim own-ok?))
    (table-rebase! t (delimited-source text d) slice)
    (unless (equal? own d) (apply-op! t (op:set-meta t 'dialect d)))
    (void)))

(define delimited-caps (capabilities #f 'first #f #f #f 'quoted #f #t))
(define csv-format
  (table-format 'csv "CSV" '("csv") delimited-caps (delimited-reader #f) (delimited-writer #\, (lambda (c) (memv c '(#\, #\;))))
                (delimited-rebase #\, (lambda (c) (memv c '(#\, #\;))))))
(define tsv-format
  (table-format 'tsv "Tab-separated text" '("tsv" "tab") delimited-caps (delimited-reader #f)
                (delimited-writer #\tab (lambda (c) (eqv? c #\tab))) (delimited-rebase #\tab (lambda (c) (eqv? c #\tab)))))
(define semicolon-format
  (table-format 'semicolon "Semicolon-separated text" '() delimited-caps (delimited-reader #f)
                (delimited-writer #\; (lambda (c) (eqv? c #\;))) (delimited-rebase #\; (lambda (c) (eqv? c #\;)))))

(for-each register-table-format! (list csv-format tsv-format semicolon-format))
