#lang racket/base
;; The Docling document model (rackmac/docling/model.rkt): Docling's fixtures walked in reading
;; order into blocks, with only what the file says: labels, heading levels, list markers as
;; stored, the five formatting flags, links, layers, table cells, pictures and comments.
(require rackunit racket/file racket/list racket/runtime-path
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt")

(define-runtime-path fixtures "data/docling")
(define (load name) (string->jdoc (file->string (build-path fixtures name))))
(define (texts b) (map run-text (block-runs b)))
(define (find-block bs ref) (findf (lambda (b) (equal? (block-ref b) ref)) bs))

(test-case "a Docling file is recognized by its schema name and version"
  (define d (load "docx_comments.docx.json"))
  (check-true (docling-document? d))
  (check-equal? (docling-version d) "1.10.0")
  (check-false (docling-document? (string->jdoc "{\"schema_name\": \"Other\"}")))
  (check-false (docling-document? (string->jdoc "[1, 2]"))))

(test-case "items are found by their references"
  (define d (load "docx_comments.docx.json"))
  (check-equal? (jref (docling-item d "#/texts/0") "label") "title")
  (check-equal? (jref (docling-item d "#/body") "name") "_root_")
  (check-false (docling-item d "#/texts/99"))
  (check-false (docling-item d "texts/0")))

(test-case "formatting flags and links come from each item; an inline group is one paragraph"
  (define bs (docling-blocks (load "unit_test_formatting.docx.json")))
  (define first5 (take bs 5))
  (check-equal? (map texts first5) '(("italic") ("bold") ("underline") ("hyperlink") ("italic and bold hyperlink")))
  (check-true (run-italic (car (block-runs (first bs)))))
  (check-true (run-bold (car (block-runs (second bs)))))
  (check-true (run-underline (car (block-runs (third bs)))))
  (check-equal? (run-link (car (block-runs (fourth bs)))) "https://github.com/DS4SD/docling")
  (define inline (sixth bs))
  (check-equal? (block-ref inline) "#/groups/0")
  (check-equal? (block-label inline) "text")
  (check-equal? (texts inline) '("Normal" "italic" "bold" "underline" "and" "hyperlink" "on the same line"))
  (check-equal? (map run-ref (block-runs inline))
                '("#/texts/5" "#/texts/6" "#/texts/7" "#/texts/8" "#/texts/9" "#/texts/10" "#/texts/11"))
  (check-false (find-block bs "#/texts/6") "an inline group's children are runs, not blocks"))

(test-case "lists: items one level deeper, markers as stored, inline content absorbed"
  (define bs (docling-blocks (load "unit_test_formatting.docx.json")))
  (define b13 (find-block bs "#/texts/13"))
  (check-equal? (block-label b13) "list_item")
  (check-equal? (block-depth b13) 1)
  (check-equal? (block-marker b13) "")
  (check-false (block-enumerated b13))
  (define b16 (find-block bs "#/texts/16"))
  (check-equal? (texts b16) '("Some" "italic" "bold" "underline")
                "a list item with no text takes its inline group as its content")
  (check-false (find-block bs "#/groups/2"))
  (define b21 (find-block bs "#/texts/21"))
  (check-equal? (block-depth b21) 2 "a list inside a list is one level deeper")
  (check-equal? (texts b21) '("Nested" "italic" "bold"))
  (define nums (docling-blocks (load "docx_list_resumed_numbering.docx.json")))
  (check-equal? (for/list ([b nums] #:when (equal? (block-label b) "list_item")) (block-marker b))
                '("1." "2." "" "" "3.") "numbers are text: the third item says 3. because the file says so")
  (check-equal? (block-level (first nums)) 1))

(test-case "page furniture can be left out; it is never mixed into the body silently"
  (define d (load "unit_test_formatting.docx.json"))
  (define all (docling-blocks d))
  (define body (docling-blocks d #:furniture? #f))
  (check-true (for/or ([b all]) (equal? (block-layer b) "furniture")))
  (check-false (for/or ([b body]) (equal? (block-layer b) "furniture")))
  (check-equal? (length body) (length (filter (lambda (b) (equal? (block-layer b) "body")) all)))
  (define pic (findf (lambda (b) (eq? (block-kind b) 'picture)) all))
  (check-equal? (block-layer pic) "furniture")
  (check-true (regexp-match? #rx"^data:image/png;base64," (block-image pic)))
  (check-equal? (sort (docling-layers d) string<?) '("body" "furniture")))

(test-case "comments ride on the items they annotate, split from Docling's author/time prefix"
  (define bs (docling-blocks (load "docx_comments.docx.json")))
  (check-false (for/or ([b bs]) (equal? (block-layer b) "notes")) "the notes layer is not shown as blocks")
  (check-equal? (map block-ref bs) '("#/texts/0" "#/texts/1" "#/texts/2" "#/texts/3" "#/texts/4"))
  (define c1 (car (block-comments (second bs))))
  (check-equal? (comment-author c1) "John Reviewer")
  (check-equal? (comment-initials c1) "JR")
  (check-equal? (comment-time c1) "2026-01-04T05:48:07.000+00:00")
  (check-equal? (comment-text c1) "This is a sample reviewer comment on the first paragraph.")
  (check-equal? (comment-ref c1) "#/texts/5")
  (check-equal? (block-comments (fourth bs)) '())
  (define anon (car (block-comments (fifth bs))))
  (check-false (comment-author anon))
  (check-equal? (comment-text anon) "Anonymous feedback on this paragraph."))

(test-case "comment prefixes: either part optional, plain text untouched"
  (define (parse s) (call-with-values (lambda () (parse-comment-text s)) list))
  (check-equal? (parse "[author: John Doe]: Simple comment.") '("John Doe" #f #f "Simple comment."))
  (check-equal? (parse "[author: A B (AB), time: T]: x") '("A B" "AB" "T" "x"))
  (check-equal? (parse "[time: T]: y") '(#f #f "T" "y"))
  (check-equal? (parse "No prefix here.") '(#f #f #f "No prefix here."))
  (check-equal? (parse "[note]: not ours") '(#f #f #f "[note]: not ours")))

(test-case "tables keep their grid, captions follow, provenance gives the page"
  (define bs (docling-blocks (load "2305.03393v1-pg9.json")))
  (define t (findf (lambda (b) (eq? (block-kind b) 'table)) bs))
  (check-true (> (block-rows t) 1))
  (check-true (> (block-cols t) 1))
  (define c0 (car (block-cells t)))
  (check-equal? (cell-text c0) "# enc-layers")
  (check-equal? (list (cell-row c0) (cell-col c0) (cell-end-row c0) (cell-end-col c0)) '(0 0 2 1) "a two-row span")
  (check-true (cell-column-header c0))
  (define after (cadr (member t bs)))
  (check-equal? (block-label after) "caption")
  (check-equal? (block-page t) 1)
  (check-equal? (block-level (find-block bs "#/texts/3")) 1)
  (check-equal? (map block-label (take bs 2)) '("page_header" "page_header")))

(test-case "code, formulas and captions keep their labels; pages come from provenance"
  (define bs (docling-blocks (load "code_and_formula.json")))
  (check-equal? (block-label (find-block bs "#/texts/3")) "code")
  (check-equal? (block-label (find-block bs "#/texts/4")) "caption")
  (check-equal? (block-label (find-block bs "#/texts/11")) "formula")
  (check-equal? (remove-duplicates (filter values (map block-page bs))) '(1 2)))

(test-case "every fixture walks without error and every block names a real item"
  (for ([p (directory-list fixtures #:build? #t)] #:when (regexp-match? #rx"[.]json$" (path->string p)))
    (define d (string->jdoc (file->string p)))
    (check-true (docling-document? d) (path->string p))
    (for ([b (docling-blocks d #:invisible? #t)])
      (check-true (and (docling-item d (block-ref b)) #t) (format "~a ~a" p (block-ref b))))))
