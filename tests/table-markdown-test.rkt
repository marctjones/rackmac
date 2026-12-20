#lang racket/base
;; table/markdown.rkt and md-table-model.rkt as its adapter (docs/TABULAR-MODE-DESIGN.md §3.5, §6): pipe
;; tables on the generic model. A table read and written untouched is unchanged; cells keep their source
;; (inline Markdown, escaped pipes) until their text changes; the Format menu's structural commands and Sort
;; Table by Column run the model's operations, so "PRIV-9" sorts before "PRIV-10" in a note too.
(require "no-front.rkt")   ; first: the note-level cases drive the real (hidden) window
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/list racket/gui/base
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/buffer.rkt" "../rackmac/ext/markdown/md-tables.rkt"
         "../rackmac/table/model.rkt" "../rackmac/table/ops.rkt" "../rackmac/ext/markdown/pipe-table.rkt"
         (only-in "../rackmac/ext/markdown/md-table-model.rkt" sort-by-column insert-row-below delete-column insert-column-right
                  delete-row column-ascending?)
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring
                  set-buffer-selection!)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

(define f (make-main-frame))

;; A note opens in the text engine, so the test drives it through rackmac/api; undo and the modified
;; flag go to its document.
(define (ed b) (engine-document-of b))
(define (note text #:name [name "t.md"])
  (define b (new-buffer! name #:mode 'markdown-mode))
  (insert-text text b)
  (send (ed b) set-modified #f)
  (set-current-buffer! b)
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (sel! b s [e s]) (set-buffer-selection! s e b))
(define (undo! b) (send (ed b) undo))

;; ---- reading and writing text --------------------------------------------------------------------

(test-case "a pipe table read and written untouched is unchanged, aligned or not"
  (for ([s (in-list '("| a | b |\n| - | - |\n| 1 | 2 |"
                      "a|b\n-|-\n1|2\n"
                      "|a|b|\n|:-|-:|\n|1|2|\n|3|4|"
                      "| Name      | Age |\n| --------- | --: |\n| Bob       |   5 |\n"
                      "| a |\n|---|\n| x \\| y |\n| <br> |"))])
    (define t (read-markdown-table s))
    (check-true (table? t) s)
    (check-equal? (write-markdown-table t) s)))

(test-case "the table's model: a header row, columns with alignments, cells as what they say"
  (define t (read-markdown-table "| Name | Age |\n|:--|--:|\n| a \\| b | line<br>two |\n| **bold** | 3 |"))
  (check-equal? (table-header-rows t) 1)
  (check-equal? (table-texts t) '(("Name" "Age") ("a | b" "line\ntwo") ("**bold**" "3")))
  (check-equal? (for/list ([c (in-vector (table-columns t))]) (column-align c)) '(left right)))

(test-case "rows are cut or padded to the header's width, as GFM does"
  (define t (read-markdown-table "| a | b |\n|---|---|\n| 1 |\n| 1 | 2 | 3 |"))
  (check-equal? (table-texts t) '(("a" "b") ("1" "") ("1" "2"))))

(test-case "text that is not a pipe table is not read as one"
  (check-false (read-markdown-table "just a line"))
  (check-false (read-markdown-table "| a | b |\n| not | delimiter |"))
  (check-false (read-markdown-table "| a | b |\n|---|"))
  (check-false (read-markdown-table "")))

(test-case "an edit makes the table canonical; cells that were not edited keep their source"
  (define t (read-markdown-table "|Name|Note|\n|-|-|\n|**Bob**|a \\| b|\n|x|<br>|"))
  (apply-op! t (op:set-cells t '((2 0 "y"))))
  (check-equal? (write-markdown-table t)
                "| Name    | Note   |\n| ------- | ------ |\n| **Bob** | a \\| b |\n| y       | <br>   |"))

(test-case "a new text is escaped: pipes and line breaks"
  (define t (read-markdown-table "| a | b |\n|---|---|\n| 1 | 2 |"))
  (apply-op! t (op:set-cells t '((1 0 "x | y") (1 1 "l1\nl2"))))
  (check-equal? (write-markdown-table t) "| a      | b        |\n| ------ | -------- |\n| x \\| y | l1<br>l2 |")
  (check-equal? (encode-markdown-cell "p|q\nr") "p\\|q<br>r")
  (check-equal? (decode-markdown-cell "p\\|q<BR/>r<br />s") "p|q\nr\ns"))

;; ---- the adapter: md-table-model.rkt's commands on the model ------------------------------------------

(define hdr '("Matter" "Status"))
(define aligns '(#f right))

(test-case "Sort Table by Column sorts \"PRIV-9\" before \"PRIV-10\", then reverses on the second run"
  (define rows '(("PRIV-10" "x") ("PRIV-9" "y") ("priv-2" "z") ("" "blank") ("PRIV-100" "w")))
  (define-values (h r a rw c) (sort-by-column hdr rows aligns 'header 0))
  (check-equal? (map car r) '("priv-2" "PRIV-9" "PRIV-10" "PRIV-100" ""))
  (check-true (column-ascending? r 0))
  (define-values (h2 r2 a2 rw2 c2) (sort-by-column h r a rw c))
  (check-equal? (map car r2) '("PRIV-100" "PRIV-10" "PRIV-9" "priv-2" "")))

(test-case "the structural commands keep every cell as written and fill new ones empty"
  (define rows '(("**a**" "x \\| y") ("b" "")))
  (define-values (h r a rw c) (insert-row-below hdr rows aligns 0 1))
  (check-equal? r '(("**a**" "x \\| y") ("" "") ("b" "")))
  (check-equal? (list rw c) '(1 1))
  (define-values (h2 r2 a2 rw2 c2) (insert-column-right hdr rows aligns 'header 0))
  (check-equal? (list h2 r2 a2 c2) (list '("Matter" "" "Status") '(("**a**" "" "x \\| y") ("b" "" "")) '(#f #f right) 1))
  (define-values (h3 r3 a3 rw3 c3) (delete-column hdr rows aligns 0 0))
  (check-equal? (list h3 r3 a3) (list '("Status") '(("x \\| y") ("")) '(right)))
  (define-values (h4 r4 a4 rw4 c4) (delete-row hdr rows aligns 1 0))
  (check-equal? (list r4 rw4) (list '(("**a**" "x \\| y")) 0)))

;; ---- in a note, through the command -------------------------------------------------------------

(define sort-note "| Matter | Status |\n|---|---|\n| PRIV-10 | a |\n| PRIV-9 | b |\n| priv-2 | c |\n")

(test-case "in a note, Sort Table by Column puts PRIV-9 before PRIV-10, in one undo step"
  (define b (note sort-note))
  (sel! b 3)
  (run-command 'table-sort-column)
  (check-equal? (text b)
                "| Matter  | Status |\n| ------- | ------ |\n| priv-2  | c      |\n| PRIV-9  | b      |\n| PRIV-10 | a      |\n")
  (undo! b)
  (check-equal? (text b) sort-note))
