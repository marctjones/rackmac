#lang racket/base
;; The Markdown pipe-table format of table/formats.rkt's registry (docs/TABULAR-MODE-DESIGN.md §3.2): registered when
;; the Markdown extension loads, taken out again when it unloads (owner undo), so a Rackmac without Markdown has no
;; pipe-table format and CSV is unaffected.
(require "../../table/model.rkt" "../../table/markdown.rkt" "../../table/formats.rkt")

(define markdown-caps (capabilities #f 'one #f #f #t 'br #f #t))
(define markdown-format
  (table-format 'markdown "Markdown table" '("md" "markdown") markdown-caps
                (lambda (text ext)
                  (define t (read-markdown-table text))
                  (values t (and (not t) "This text is not a Markdown pipe table.")))
                (lambda (t) (values (write-markdown-table t) #f))
                #f))

(register-table-format! markdown-format)
