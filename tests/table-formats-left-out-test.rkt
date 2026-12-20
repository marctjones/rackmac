#lang racket/base
;; Tables and Markdown each register their own table formats (table/formats.rkt's registry starts empty): with one left
;; out the other's formats still work, and what was left out is simply not offered. Loaded through the real loader.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/file racket/class "with-builtin-extensions.rkt"
         "../rackmac/table/formats.rkt" "../rackmac/table/model.rkt"
         (only-in "../rackmac/editor.rkt" open-file! kill-buffer!) (only-in "../rackmac/mode.rkt" find-mode))

(define (keys) (map table-format-key (registered-formats)))
(check-equal? (keys) '() "nothing registers until its extension loads")

(test-case "Markdown left in, Tables left out: pipe tables read and write, CSV is not a format"
  (with-builtin-extensions '(markdown)
    (check-equal? (keys) '(markdown))
    (check-false (find-format 'csv))
    (check-false (format-for-path "a.csv"))
    (define-values (t problem) (read-format (find-format 'markdown) "| a | b |\n| - | - |\n| 1 | 2 |\n"))
    (check-false problem)
    (check-equal? (table-nrows t) 2 "the header row and one body row")
    (define-values (text slice) (write-format (find-format 'markdown) t))
    (check-regexp-match #rx"[|] a [|] b [|]" text))
  (check-equal? (keys) '() "its format goes when it unloads"))

(test-case "Tables left in, Markdown left out: CSV, TSV and semicolon work and a .csv file opens as a table"
  (with-builtin-extensions '(tables)
    (check-equal? (keys) '(csv tsv semicolon))
    (check-false (find-format 'markdown))
    (check-eq? (table-format-key (format-for-path "x.csv")) 'csv)
    (define-values (t problem) (read-format (find-format 'csv) "a,b\n1,2\n" #:extension "csv"))
    (check-false problem)
    (check-equal? (table-ncols t) 2)
    (define p (make-temporary-file "left-out~a.csv"))
    (display-to-file "a,b\n1,2\n" p #:exists 'truncate)
    (check-not-false (find-mode 'table-mode) "Tables' Language is there")
    (define b (open-file! p))
    (check-eq? (send b get-mode) 'table-mode "the file opens as a table without Markdown")
    (kill-buffer! b)
    (delete-file p))
  (check-equal? (keys) '() "its formats go when it unloads"))
