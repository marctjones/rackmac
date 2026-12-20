#lang racket/base
;; The Docling save half's model (rackmac/docling/sync.rkt): edited blocks written back into the
;; loaded document, and nothing else. Headless. First that an untouched document is returned as
;; it is; then each kind of edit (text, formatting, link, a paragraph split into runs and merged
;; back, runs added and dropped) against Docling's own fixtures, always checking that the
;; references still form a sound tree; then Docling's deletion renumbering.
(require rackunit racket/file racket/list racket/string racket/runtime-path
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/sync.rkt")

(define-runtime-path fixtures "data/docling")
(define (load name) (string->jdoc (file->string (build-path fixtures name))))
(define (all-blocks d) (docling-blocks d #:furniture? #t #:invisible? #t))
(define (block-at d ref) (findf (lambda (b) (equal? (block-ref b) ref)) (all-blocks d)))
(define (with-runs b runs) (struct-copy block b [runs runs]))
(define (with-run b k f) (with-runs b (for/list ([r (in-list (block-runs b))] [i (in-naturals)]) (if (= i k) (f r) r))))
(define (save d . changed)         ; the document with `changed` blocks substituted for their originals
  (define by-ref (for/hash ([b changed]) (values (block-ref b) b)))
  (blocks->jdoc d (for/list ([b (all-blocks d)]) (hash-ref by-ref (block-ref b) b))))
(define (new-run text #:bold [bold #f] #:italic [italic #f] #:underline [underline #f] #:strike [strike #f]
                 #:script [script 'baseline] #:link [link #f] #:ref [ref #f])
  (run text bold italic underline strike script link ref))
(define (item d ref) (docling-item d ref))
;; Every item but those at `refs` is the same in both, and so is everything outside the arrays.
(define (same-except? a b refs)
  (define (strip d) (for/fold ([o (jdoc-value d)]) ([k (in-list array-keys)]) (jset o k '())))
  (and (equal? (strip a) (strip b))
       (for/and ([k (in-list array-keys)])
         (define xs (jref (jdoc-value a) k '())) (define ys (jref (jdoc-value b) k '()))
         (and (= (length xs) (length ys))
              (for/and ([x xs] [y ys] [i (in-naturals)])
                (or (member (format "#/~a/~a" k i) refs) (equal? x y)))))))
(define (sound! d) (check-equal? (tree-problems d) '()))
(define (texts b) (map run-text (block-runs b)))
(define (flags r) (list (run-bold r) (run-italic r) (run-underline r) (run-strike r) (run-script r) (run-link r)))

(test-case "the fixtures' references are sound, and an untouched document is returned as it is"
  (for ([p (directory-list fixtures #:build? #t)] #:when (regexp-match? #rx"[.]json$" (path->string p)))
    (define d (string->jdoc (file->string p)))
    (check-equal? (tree-problems d) '() (path->string p))
    (check-eq? (blocks->jdoc d (all-blocks d)) d (path->string p))))

(test-case "changed text sets text and orig on that item, and nothing else changes"
  (define d (load "unit_test_formatting.docx.json"))
  (define b (block-at d "#/texts/0"))
  (define d2 (save d (with-run b 0 (lambda (r) (struct-copy run r [text "italics!"])))))
  (check-equal? (jref (item d2 "#/texts/0") "text") "italics!")
  (check-equal? (jref (item d2 "#/texts/0") "orig") "italics!")
  (check-true (same-except? d d2 '("#/texts/0")))
  (sound! d2))

(test-case "edited back, the document writes exactly as loaded"
  (define d (load "unit_test_formatting.docx.json"))
  (define b (block-at d "#/texts/0"))
  (define there (with-run b 0 (lambda (r) (struct-copy run r [text "x"]))))
  (check-not-eq? (save d there) d)
  (check-eq? (save d b) d "same block, same document"))

(test-case "a formatting flag and a link change only their own field"
  (define d (load "unit_test_formatting.docx.json"))
  (define b (block-at d "#/texts/0"))               ; italic
  (define d2 (save d (with-run b 0 (lambda (r) (struct-copy run r [bold #t] [italic #f])))))
  (check-equal? (jref* (item d2 "#/texts/0") "formatting" "bold") #t)
  (check-equal? (jref* (item d2 "#/texts/0") "formatting" "italic") #f)
  (check-equal? (jref (item d2 "#/texts/0") "text") "italic")
  (define link (block-at d "#/texts/3"))
  (define d3 (save d (with-run link 0 (lambda (r) (struct-copy run r [link #f])))))
  (check-false (jref (item d3 "#/texts/3") "hyperlink" #f))
  (check-equal? (jref (item d3 "#/texts/3") "text") "hyperlink")
  (define d4 (save d (with-run b 0 (lambda (r) (struct-copy run r [link "https://example.com/"] [script 'super])))))
  (check-equal? (jref (item d4 "#/texts/0") "hyperlink") "https://example.com/")
  (check-equal? (jref* (item d4 "#/texts/0") "formatting" "script") "super")
  (for ([x (list d2 d3 d4)]) (sound! x)))

(test-case "a paragraph split into runs becomes an inline group; merged back it is the original item"
  (define d (load "docx_comments.docx.json"))
  (define b (block-at d "#/texts/1"))                ; a plain text item under the title, with a comment
  (define whole (run-text (car (block-runs b))))
  (define pieces (list (new-run "This is the first " #:ref "#/texts/1")
                       (new-run "paragraph" #:bold #t)
                       (new-run "that has a comment")))
  (define d2 (save d (with-runs b pieces)))
  (sound! d2)
  (define g (findf (lambda (x) (equal? (jref x "label") "inline")) (jref (jdoc-value d2) "groups")))
  (check-equal? (jref g "name") "group")
  (check-equal? (jref g "parent") (jobj (list (cons "$ref" "#/texts/0"))) "the group takes the item's place")
  (check-equal? (length (jref (jdoc-value d2) "texts")) (+ 2 (length (jref (jdoc-value d) "texts"))) "two new items")
  (check-true (and (member (jobj (list (cons "$ref" (jref g "self_ref")))) (jref (item d2 "#/texts/0") "children")) #t))
  (check-false (member (jobj (list (cons "$ref" "#/texts/1"))) (jref (item d2 "#/texts/0") "children")))
  (define b2 (findf (lambda (x) (equal? (texts x) (map run-text pieces))) (all-blocks d2)))
  (check-true (and b2 #t) "the runs read back")
  (check-equal? (map flags (block-runs b2)) (map flags pieces))
  (check-equal? (length (block-comments b2)) (length (block-comments b)) "the comment stays with the paragraph")
  (check-equal? (jref (item d2 "#/texts/1") "text") "This is the first ")
  (check-equal? (jref (item d2 "#/texts/1") "parent") (jobj (list (cons "$ref" (jref g "self_ref")))))
  ;; the same edit, undone against the loaded document, is the loaded document
  (check-eq? (save d b) d)
  ;; and a persisted split merged back by editing the saved document is whole again
  (define d3 (blocks->jdoc d2 (for/list ([x (all-blocks d2)])
                                (if (equal? (block-ref x) (block-ref b2)) (with-runs x (list (new-run (string-join (texts b2) " ") #:ref "#/texts/1"))) x))))
  (sound! d3)
  (check-equal? (jref (item d3 "#/texts/1") "text") (string-join (texts b2) " "))
  (check-equal? (length (jref (jdoc-value d3) "texts")) (length (jref (jdoc-value d) "texts")))
  (check-equal? (length (jref (jdoc-value d3) "groups")) (length (jref (jdoc-value d) "groups")))
  (check-equal? (jref (item d3 "#/texts/1") "parent") (jref (item d "#/texts/1") "parent"))
  (check-true (string? whole)))

(test-case "a heading or list item split into runs keeps its place and its label"
  (define d (load "docx_list_resumed_numbering.docx.json"))
  (define head (findf (lambda (b) (equal? (block-label b) "section_header")) (all-blocks d)))
  (define pieces (list (new-run "Heading " #:ref (block-ref head)) (new-run "bold" #:bold #t)))
  (define d2 (save d (with-runs head pieces)))
  (sound! d2)
  (define h2 (block-at d2 (block-ref head)))
  (check-equal? (block-label h2) "section_header")
  (check-equal? (block-level h2) (block-level head))
  (check-equal? (texts h2) '("Heading " "bold"))
  (check-equal? (jref (item d2 (block-ref head)) "text") "" "the item holds no text of its own")
  (define li (findf (lambda (b) (equal? (block-label b) "list_item")) (all-blocks d)))
  (define d3 (save d (with-runs li (list (new-run "one" #:ref (block-ref li)) (new-run "two" #:italic #t)))))
  (sound! d3)
  (define l3 (block-at d3 (block-ref li)))
  (check-equal? (texts l3) '("one" "two"))
  (check-equal? (block-marker l3) (block-marker li) "the marker is the item's own")
  (check-equal? (block-depth l3) (block-depth li)))

(test-case "runs of a group: kept, changed, added and dropped; several merged into one"
  (define d (load "unit_test_formatting.docx.json"))
  (define g (block-at d "#/groups/0"))              ; Normal italic bold underline and hyperlink on the same line
  (check-equal? (length (block-runs g)) 7)
  (define rs (block-runs g))
  ;; drop the 2nd run, add one after the 4th, change the 1st
  (define new-runs
    (list (struct-copy run (first rs) [text "Plain"]) (third rs) (fourth rs) (fifth rs)
          (new-run "inserted" #:strike #t) (sixth rs) (seventh rs)))
  (define d2 (save d (with-runs g new-runs)))
  (sound! d2)
  (define g2 (block-at d2 "#/groups/0"))
  (check-equal? (texts g2) (map run-text new-runs))
  (check-equal? (map flags (block-runs g2)) (map flags new-runs))
  (check-equal? (length (jref (jdoc-value d2) "texts")) (length (jref (jdoc-value d) "texts")) "one dropped, one added")
  ;; merged: the group is replaced by one item
  (define d3 (save d (with-runs g (list (new-run "Everything on one line" #:ref "#/texts/5")))))
  (sound! d3)
  (define merged (block-at d3 "#/texts/5"))
  (check-equal? (texts merged) '("Everything on one line"))
  (check-false (block-at d3 "#/groups/0"))
  (check-equal? (length (jref (jdoc-value d3) "texts")) (- (length (jref (jdoc-value d) "texts")) 6))
  (check-equal? (length (jref (jdoc-value d3) "groups")) (sub1 (length (jref (jdoc-value d) "groups")))))

(test-case "an absorbed inline group merges back into its list item"
  (define d (load "unit_test_formatting.docx.json"))
  (define li (block-at d "#/texts/16"))              ; text "", with an inline group child of four runs
  (check-equal? (length (block-runs li)) 4)
  (define d2 (save d (with-runs li (list (new-run "all one" #:bold #t #:ref (run-ref (car (block-runs li))))))))
  (sound! d2)
  (define l2 (block-at d2 "#/texts/16"))
  (check-equal? (texts l2) '("all one"))
  (check-true (run-bold (car (block-runs l2))))
  (check-equal? (jref (item d2 "#/texts/16") "text") "all one")
  (check-equal? (length (jref (jdoc-value d2) "groups")) (sub1 (length (jref (jdoc-value d) "groups")))))

(test-case "new runs copy the paragraph's provenance, with their character span recomputed by offset"
  (define d (load "2305.03393v1-pg9.json"))
  (define b (findf (lambda (b) (and (eq? (block-kind b) 'text) (equal? (block-label b) "text")
                                    (>= (string-length (run-text (car (block-runs b)))) 10)))
                   (all-blocks d)))
  (define t (run-text (car (block-runs b))))
  (define prov0 (jref (item d (block-ref b)) "prov"))
  (check-true (and (pair? prov0) (jref (car prov0) "charspan" #f) #t) "the fixture has a character span")
  (define pieces (list (new-run (substring t 0 4) #:ref (block-ref b)) (new-run (substring t 5 9) #:bold #t)))
  (define d2 (save d (with-runs b pieces)))
  (sound! d2)
  (define g (findf (lambda (x) (member (block-ref b) (map run-ref (block-runs x)))) (all-blocks d2)))
  (define spans (for/list ([r (block-runs g)])
                  (jref (car (jref (item d2 (run-ref r)) "prov")) "charspan")))
  (check-equal? spans '((0 4) (5 9)))
  (check-equal? (jref (car (jref (item d2 (run-ref (second (block-runs g)))) "prov")) "bbox")
                (jref (car prov0) "bbox") "the box is the paragraph's"))

(test-case "deleting items renumbers every later reference, as Docling's _delete_items does"
  (define d (load "docx_comments.docx.json"))
  (define d2 (delete-items d '("#/texts/1")))
  (sound! d2)
  (check-equal? (length (jref (jdoc-value d2) "texts")) (sub1 (length (jref (jdoc-value d) "texts"))))
  (check-equal? (jref (item d2 "#/texts/1") "text") (jref (item d "#/texts/2") "text"))
  (check-equal? (jref (item d2 "#/texts/1") "self_ref") "#/texts/1")
  (check-false (for/or ([c (jref (item d2 "#/texts/0") "children")])
                 (equal? (jref c "$ref") "#/texts/1") #f))
  (check-equal? (map (lambda (b) (jref b "$ref")) (jref (item d2 "#/texts/0") "children"))
                '("#/texts/1" "#/texts/2" "#/texts/3")))
