#lang racket/base
;; New rows and columns of a table on a slide, and rows and columns taken out, with cells that are merged. The files are made here.
(require rackunit racket/list racket/string
         "../main.rkt" "../file.rkt" "../table-edit.rkt" "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-slides/main.rkt" "../../rackmac-flow/main.rkt"
         "build.rkt" "deck.rkt")

;; The deck with another first slide.
(define (with-first slide) (presentation-with p (hash (slide-name 1) (string->bytes/utf-8 slide))))
;; Each cell: its words, or a pair of them and what it says of merging.
(define (cell c)
  (define-values (said more) (if (pair? c) (values (car c) (cdr c)) (values c "")))
  (format "<a:tc ~a><a:txBody><a:bodyPr/><a:p><a:pPr algn=\"r\"/><a:r><a:rPr b=\"1\"/><a:t>~a</a:t></a:r></a:p></a:txBody><a:tcPr anchor=\"b\"/></a:tc>" more said))
(define (table-of #:x [x 0] . rows)
  (define columns (length (first rows)))
  (with-first
   (sld (format (string-append "<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id=\"5\" name=\"T\"/><p:cNvGraphicFramePr/><p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x=\"~a\" y=\"0\"/><a:ext cx=\"~a\" cy=\"~a\"/></p:xfrm>"
                               "<a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/table\"><a:tbl><a:tblPr/><a:tblGrid>~a</a:tblGrid>~a</a:tbl></a:graphicData></a:graphic></p:graphicFrame>")
                x (* columns 1000) (* 100 (length rows))
                (string-append* (for/list ([i columns]) (format "<a:gridCol w=\"1000\"><a:extLst><a:ext uri=\"id\"><id val=\"~a\"/></a:ext></a:extLst></a:gridCol>" i)))
                (string-append* (for/list ([r rows] [i (in-naturals)]) (format "<a:tr h=\"100\">~a<a:extLst><a:ext uri=\"id\"><id val=\"r~a\"/></a:ext></a:extLst></a:tr>" (string-append* (map cell r)) i)))))))
(define (table q) (first (all-in (tree q (slide-name 1)) "tbl")))
;; The words, and for a merged one over how many columns and rows, or 'covered.
(define (cells q)
  (for/list ([r (named (table q) "tr")])
    (for/list ([c (named r "tc")])
      (define (n key) (string->number (x-attr c key "1")))
      (define said (string-append* (map x-text (all-in c "t"))))
      (cond [(or (x-attr c 'hMerge) (x-attr c 'vMerge)) 'covered] [(= 1 (n 'gridSpan) (n 'rowSpan)) said] [else (list said (n 'gridSpan) (n 'rowSpan))]))))
;; at: the row and the column of the cell
(define (change q r c what)
  (define frame (car (last (hash-ref (slide-attrs (first (deck-slides (deck-of q)))) 'things))))
  (define after (with-table-change q (slide-name 1) (list frame 2 0 0 (+ 2 r) c) what))
  (define its (saved after))
  (check-whole its (format "~a" what))
  ;; as many cells in every row as columns, each id once, and the frame as large as the table
  (define widths (map (lambda (g) (string->number (x-attr g 'w))) (all-in (table its) "gridCol")))
  (check-equal? (remove-duplicates (map length (cells its))) (list (length widths)))
  (define ids (map (lambda (i) (x-attr i 'val)) (all-in (table its) "id")))
  (check-equal? (remove-duplicates ids) ids)
  (define ext (first-named (first-named (first (all-in (tree its (slide-name 1)) "graphicFrame")) "xfrm") "ext"))
  (check-equal? (map (lambda (k) (string->number (x-attr ext k))) '(cx cy))
                (list (apply + widths) (for/sum ([r (named (table its) "tr")]) (string->number (x-attr r 'h)))))
  (check-true (pair? (table-rows (first (flow-doc-blocks (frame-content (last (slide-frames (first (deck-slides (deck-of its)))))))))) "it can be read")
  its)
(define (after q r c what) (cells (change q r c what)))

(define plain (table-of '("a" "b") '("c" "d")))
(test-case "a new row or column stands beside the cell's, empty, and looks like it"
  (check-equal? (after plain 0 1 'row-above) '(("" "") ("a" "b") ("c" "d")))
  (check-equal? (after plain 0 1 'row-below) '(("a" "b") ("" "") ("c" "d")))
  (check-equal? (after plain 1 1 'row-below) '(("a" "b") ("c" "d") ("" "")))
  (check-equal? (after plain 1 0 'column-left) '(("" "a" "b") ("" "c" "d")))
  (check-equal? (after plain 1 0 'column-right) '(("a" "" "b") ("c" "" "d")))
  (check-equal? (after plain 1 1 'column-right) '(("a" "b" "") ("c" "d" "")))
  (define new (first (named (second (named (table (change plain 0 0 'row-below)) "tr")) "tc")))
  (check-equal? (x-attr (first-named new "tcPr") 'anchor) "b")
  (check-equal? (map (lambda (e) (x-attr e 'algn)) (all-in new "pPr")) '("r"))
  (check-equal? (map (lambda (e) (x-attr e 'b)) (all-in new "endParaRPr")) '("1")))

(test-case "a row or column goes with its words, and the only one stays"
  (check-equal? (after plain 0 0 'delete-row) '(("c" "d")))
  (check-equal? (after plain 1 1 'delete-column) '(("a") ("c")))
  (check-exn #rx"only row" (lambda () (change (table-of '("a" "b")) 0 0 'delete-row)))
  (check-exn #rx"only column" (lambda () (change (table-of '("a") '("b")) 0 0 'delete-column))))

(define row-pair (cons "" "vMerge=\"1\""))
;; b goes over two rows, and the last row's e over two columns
(define merged (table-of (list "a" '("b" . "rowSpan=\"2\"")) (list "c" row-pair) (list '("e" . "gridSpan=\"2\"") '("" . "hMerge=\"1\""))))
(test-case "merged cells grow, shrink and stay whole"
  (check-equal? (after merged 0 0 'row-below) '(("a" ("b" 1 3)) ("" covered) ("c" covered) (("e" 2 1) covered)))
  (check-equal? (after merged 0 1 'row-below) '(("a" ("b" 1 2)) ("c" covered) ("" "") (("e" 2 1) covered)) "below all that it goes over")
  (check-equal? (after merged 0 0 'row-above) '(("" "") ("a" ("b" 1 2)) ("c" covered) (("e" 2 1) covered)))
  (check-equal? (after merged 0 0 'delete-row) '(("c" "b") (("e" 2 1) covered)) "its words move to where it goes on")
  (check-equal? (after merged 1 0 'delete-row) '(("a" "b") (("e" 2 1) covered)))
  (check-equal? (after merged 0 1 'delete-row) '((("e" 2 1) covered)) "both of its rows")
  (check-equal? (after merged 0 0 'column-right) '(("a" "" ("b" 1 2)) ("c" "" covered) (("e" 3 1) covered covered)))
  (check-equal? (after merged 0 0 'delete-column) '((("b" 1 2)) (covered) ("e"))))

(test-case "a cell over rows and columns"
  (define square (table-of (list '("a" . "gridSpan=\"2\" rowSpan=\"2\"") '("" . "rowSpan=\"2\" hMerge=\"1\"") "x")
                           (list '("" . "gridSpan=\"2\" vMerge=\"1\"") '("" . "hMerge=\"1\" vMerge=\"1\"") "y")))
  (check-equal? (after square 1 2 'row-above) '((("a" 2 3) covered "x") (covered covered "") (covered covered "y")))
  (check-equal? (after square 0 2 'delete-row) '((("a" 2 1) covered "y")))
  (check-equal? (after square 1 2 'delete-row) '((("a" 2 1) covered "x")))
  (check-equal? (after square 0 2 'delete-column) '((("a" 2 2) covered) (covered covered))))

(test-case "a table that would not fit makes room, and one that is no whole table is left alone"
  (define wide (table-of #:x (- 12192000 2000) '("a" "b")))
  (check-equal? (map (lambda (g) (x-attr g 'w)) (all-in (table (change (table-of '("a" "b")) 0 0 'column-right)) "gridCol")) '("1000" "1000" "1000"))
  (check-equal? (map (lambda (g) (x-attr g 'w)) (all-in (table (with-table-change wide (slide-name 1) (list 2 2 0 0 2 0) 'column-right)) "gridCol")) '("667" "667" "667"))
  (check-exn #rx"not one for every column" (lambda () (change (table-of '("a" "b") '("c")) 0 0 'row-below)))
  (check-exn #rx"changed since" (lambda () (change plain 7 0 'row-below))))
