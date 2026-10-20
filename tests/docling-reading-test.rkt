#lang racket/base
;; The Reading view of a Docling document (docs/DOCLING-MODE-DESIGN.md §11): what a person sees, from
;; small built documents (tests/docling-build.rkt) and, when RACKMAC_DOCLING_SAMPLES names the folder
;; of the ten real samples (§11.1), from those. Every check that changes the look also checks that an
;; unedited file still saves byte for byte.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/class racket/list racket/string racket/gui/base
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/modes.rkt" "../rackmac/lang-docling.rkt" "../rackmac/command.rkt"
         "../rackmac/docling-view.rkt" "../rackmac/docling-edit.rkt" "../rackmac/docling-table.rkt"
         "../rackmac/docling/json.rkt" "../rackmac/docling/model.rkt"
         "docling-build.rkt")

(define dir (make-temporary-file "rackmac-docling-reading~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (open-text text) (let ([b (open-file! (write-docling-file dir text))]) (set-current-buffer! b) b))
(define (open-sample name) (let ([b (open-file! (sample-path name))]) (set-current-buffer! b) b))
(define (lines b) (string-split (send b document-text) "\n"))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (unchanged? b) (equal? (send b file-bytes) (file->bytes (send b get-path))))
(define (structure! on?)
  (setting-set! 'docling-show-labels on?)
  (for ([b (in-list (all-buffers))] #:when (docling-shown? b)) (docling-rerender! b)))
;; Each paragraph's head info, in page order.
(define (infos b) (for*/list ([p (in-range (add1 (send b last-paragraph)))] [i (in-value (paragraph-info b p))] #:when i) i))
(define (count-of s xs) (length (filter (lambda (x) (equal? x s)) xs)))

;; ---- rich table cells (#509) -------------------------------------------------------------------

;; A table whose first cell is a rich cell: a group under the table, named by the cell's `ref`.
(define rich-doc
  (docling-doc->string
   (list (txt "#/body" "text" "Before the table")
         (txt "#/groups/0" "text" "Feature" #:formatting '(("bold" . #t)))
         (txt "#/groups/0" "text" "in bold")
         (txt "#/body" "text" "After the table")
         (grp "#/tables/0" "unspecified" "rich_cell_group_1_0_0" #:children '("#/texts/1" "#/texts/2"))
         (tbl "#/body" 1 2 (list (cell-at 0 0 "Feature in bold" #:header #t #:ref "#/groups/0") (cell-at 0 1 "Plain" #:header #t))
              #:children '("#/groups/0")))
   #:body '("#/texts/0" "#/tables/0" "#/texts/3")))

(test-case "a rich cell's text is drawn in its grid only, not again after the table"
  (for ([on? '(#f #t)])
    (structure! on?)
    (define b (open-text rich-doc))
    (check-equal? (count-of "Feature" (lines b)) 0 "no loose paragraph repeats the cell")
    (check-equal? (length (regexp-match* #rx"Feature" (send b document-text))) 1 "the grid stands for it once")
    (check-equal? (map hd-kind (infos b)) '(text table text))
    (check-true (unchanged? b) "an unedited file saves byte for byte")
    (kill-buffer! b))
  (structure! #f))

(test-case "editing around a table with rich cells leaves the cells' items as they were"
  (define b (open-text rich-doc))
  (define p (send b position-paragraph (caar (regexp-match-positions #rx"After" (send b document-text #:keep-positions? #t)))))
  (send b insert "Text " (add1 (send b paragraph-start-position p)))
  (define d (saved b))
  (check-equal? (jref (docling-item d "#/texts/1") "text") "Feature")
  (check-equal? (jref (docling-item d "#/texts/3") "text") "Text After the table")
  (check-equal? (map (lambda (c) (jref c "$ref")) (jref (docling-item d "#/tables/0") "children")) '("#/groups/0"))
  (kill-buffer! b))

;; ---- text inside pictures (#510) ---------------------------------------------------------------

(define picture-doc
  (docling-doc->string
   (list (txt "#/body" "text" "Before the figure")
         (txt "#/pictures/0" "caption" "Figure 1: a chart")
         (txt "#/pictures/0" "text" "42")
         (txt "#/pictures/0" "text" "17")
         (txt "#/body" "text" "After the figure")
         (pic "#/body" #:children '("#/texts/1" "#/texts/2" "#/texts/3") #:captions '("#/texts/1")))
   #:body '("#/texts/0" "#/pictures/0" "#/texts/4")))

(test-case "Reading hides the text a converter found inside a picture; its caption stays"
  (structure! #f)
  (define b (open-text picture-doc))
  (define ls (lines b))
  (check-false (member "42" ls))
  (check-false (member "17" ls))
  (check-not-false (member "Figure 1: a chart" ls) "a caption is not text inside the picture")
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "Structure shows it, after its picture"
  (structure! #t)
  (define b (open-text picture-doc))
  (define kinds (map (lambda (i) (cons (hd-kind i) (hd-label i))) (infos b)))
  (check-equal? (map car kinds) '(text picture text text text text))
  (check-not-false (member "42" (lines b)))
  (check-true (unchanged? b))
  (structure! #f)
  (kill-buffer! b))

(test-case "hidden is not gone: editing in Reading keeps the picture's text in the file"
  (structure! #f)
  (define b (open-text picture-doc))
  (define p (send b position-paragraph (caar (regexp-match-positions #rx"After" (send b document-text #:keep-positions? #t)))))
  (send b insert "Just " (add1 (send b paragraph-start-position p)))
  ;; and a structural edit: Enter splits the first paragraph, which re-orders the body's children
  (send b set-position (+ 1 (send b paragraph-start-position 0) 6))
  (run-command 'docling-enter)
  (define d (saved b))
  (check-equal? (for/list ([r (in-list (jref (docling-item d "#/pictures/0") "children"))]) (jref (docling-item d (jref r "$ref")) "text"))
                '("Figure 1: a chart" "42" "17"))
  (check-true (picture-text? d "#/texts/2"))
  (check-false (picture-text? d "#/texts/1") "the caption")
  (kill-buffer! b))

;; ---- the real samples ----------------------------------------------------------------------------

(when samples-dir
  (test-case "samples: rich cells once (docx_rich_tables_01, the 10-Q)"
    (structure! #f)
    (define b (open-sample "docx_rich_tables_01.docx.json"))
    (check-equal? (length (regexp-match* #rx"Reorganize into the mandatory sequence" (send b document-text))) 1)
    (check-true (unchanged? b))
    (kill-buffer! b)
    (define q (open-sample "grve_10q_htm.xml.json"))
    (check-equal? (length (regexp-match* #rx"Schedule of dividends payable, related party" (send q document-text))) 2 "once in each of its two tables")
    (check-true (unchanged? q))
    (kill-buffer! q))
  (test-case "samples: 2203.01017v2 hides 290 picture texts (304 children less 14 captions) in Reading and shows them in Structure"
    (define (picture-texts b)
      (define d (docling-document-of b))
      (for/sum ([i (in-list (infos b))] #:when (and (hd-block i) (picture-text? d (block-ref (hd-block i))))) 1))
    (structure! #f)
    (define b (open-sample "2203.01017v2.json"))
    (check-equal? (picture-texts b) 0)
    (check-true (unchanged? b))
    (structure! #t)
    (check-equal? (picture-texts b) 290)
    (structure! #f)
    (kill-buffer! b)))
(unless samples-dir
  (displayln "docling-reading-test: RACKMAC_DOCLING_SAMPLES is not set; the sample checks are skipped."))
