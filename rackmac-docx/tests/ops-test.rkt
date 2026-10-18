#lang racket/base
;; The editing operations (docs/RICH-DOCUMENTS-DESIGN.md §2.1, rd-ops): what each one does on
;; hand-made documents, then the acceptance of §8 on random ones: random operations, then save and
;; reload, equal the model; undoing each gives the previous model; parts and paragraphs the operations
;; never touched still round-trip.
;;
;; The random documents are generated here, in the manner of compare-test.rkt's (whose generator is
;; internal to its test module): every paragraph carries a w14:paraId, as Word writes them, so ids are
;; the same after a save and a reload; the content is what the operations handle (text runs, tabs,
;; breaks, hyperlinks, bookmarks, comment ranges, w:ins and w:del wrappers, whole fields, a table, a
;; paragraph-mark revision) and the documents hold no drawings.
(require racket/list racket/string rackunit
         "../xml.rkt" "../package.rkt" "../model.rkt" "../revisions.rkt" "../comments.rkt" "../projection.rkt"
         "../ops.rkt" "build.rkt")

;; ---- helpers ----------------------------------------------------------------------------------

(define plain-namespaces "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"")
(define (doc body #:parts [parts '()] #:w14? [w14? #t])
  (open-docx (if w14?
                 (docx-bytes body #:parts parts)
                 (package->bytes (make-package (doc-xml body #:root-attrs plain-namespaces) #:parts parts)))))
(define (st-of body #:parts [parts '()] #:w14? [w14? #t]) (make-edit-state (doc body #:parts parts #:w14? w14?)))
(define (r text [rpr ""])
  (format "<w:r>~a<w:t xml:space=\"preserve\">~a</w:t></w:r>" (if (string=? rpr "") "" (format "<w:rPr>~a</w:rPr>" rpr)) text))
(define (p id #:ppr [ppr ""] . inner)
  (format "<w:p w14:paraId=\"~a\">~a~a</w:p>" id (if (string=? ppr "") "" (format "<w:pPr>~a</w:pPr>" ppr)) (string-append* inner)))
(define (p* . inner) (format "<w:p>~a</w:p>" (string-append* inner)))
(define (ins id author . inner)
  (format "<w:ins w:id=\"~a\" w:author=\"~a\" w:date=\"2026-10-01T00:00:00Z\">~a</w:ins>" id author (string-append* inner)))
(define (del id author text)
  (format "<w:del w:id=\"~a\" w:author=\"~a\" w:date=\"2026-10-01T00:00:00Z\"><w:r><w:delText xml:space=\"preserve\">~a</w:delText></w:r></w:del>" id author text))
(define (field result)
  (string-append "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText xml:space=\"preserve\"> PAGE </w:instrText></w:r>"
                 "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>" result "</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r>"))
(define sect "<w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/></w:sectPr>")

(define (d-of st) (edit-state-docx st))
(define (para-ref st id) (for/first ([q (in-list (all-paragraphs (docx-body (d-of st))))] #:when (equal? (para-id q) id)) q))
(define (pvs d) (projection-paragraphs (projection-blocks (docx-projection d))))
(define (texts st) (for/list ([pv (in-list (pvs (d-of st)))]) (cons (para-view-id pv) (para-view-text pv))))
(define (text-of st id) (cdr (assoc id (texts st))))
(define (ids st) (map car (texts st)))
(define (op1 f st . args) (let-values ([(s c) (apply f st args)]) s))
(define (refused? thunk) (with-handlers ([exn:fail:docx-op? (lambda (e) #t)]) (thunk) #f))
(define (reload st) (open-docx (edit-state->bytes st)))
(define (saved-equal? st)
  (define again (reload st))
  (and (equal? (docx-body again) (docx-body (d-of st)))
       (equal? (docx-comments again) (docx-comments (d-of st)))))
(define (para-xml st id) (x->string (block->x (para-ref st id))))

;; ---- insert-text ------------------------------------------------------------------------------

(test-case "insert-text: at the start, middle and end of a paragraph, in the run it continues"
  (define st (st-of (p "A1" (r "Hello world" "<w:b/>"))))
  (define s1 (op1 insert-text st '("A1" . 5) ","))
  (check-equal? (text-of s1 "A1") "Hello, world")
  (check-equal? (length (para-kids (para-ref s1 "A1"))) 1 "still one run: the text went into it")
  (check-equal? (text-of (op1 insert-text st '("A1" . 0) ">> ") "A1") ">> Hello world")
  (check-equal? (text-of (op1 insert-text st '("A1" . 11) "!") "A1") "Hello world!")
  (check-true (regexp-match? #rx"<w:b/>" (para-xml s1 "A1")) "the formatting stays")
  (check-true (regexp-match? #rx"xml:space=\"preserve\"" (para-xml (op1 insert-text st '("A1" . 11) " ") "A1")))
  (check-equal? (edit-state-version s1) 1)
  (check-true (saved-equal? s1)))

(test-case "insert-text: a tab becomes w:tab; a line break and a control character are refused; \"\" is no change"
  (define st (st-of (p "A1" (r "ab"))))
  (define s1 (op1 insert-text st '("A1" . 1) "x\ty"))
  (check-equal? (text-of s1 "A1") "ax\tyb")
  (check-true (regexp-match? #rx"<w:tab/>" (para-xml s1 "A1")))
  (check-true (refused? (lambda () (insert-text st '("A1" . 1) "a\nb"))))
  (check-true (refused? (lambda () (insert-text st '("A1" . 1) "a\u0001b"))))
  (check-true (refused? (lambda () (insert-text st '("A1" . 3) "x"))) "past the end")
  (check-true (refused? (lambda () (insert-text st '("nope" . 0) "x"))))
  (define-values (same c) (insert-text st '("A1" . 1) ""))
  (check-eq? same st "no change: the same state, no version, no log")
  (check-equal? (changes-changed c) '()))

(test-case "insert-text: inside an insertion it splits the wrapper (fresh id); inside a deletion it goes to the nearest edge; inside a hyperlink it stays"
  (define st (st-of (p "A1" (r "ab") (ins 5 "J. Roe" (r "cdef")) (del 6 "J. Roe" "ghij")
                       "<w:hyperlink w:anchor=\"t\"><w:r><w:t>link</w:t></w:r></w:hyperlink>")))
  (check-equal? (text-of st "A1") "abcdefghijlink")
  (define s1 (op1 insert-text st '("A1" . 4) "X"))
  (check-equal? (text-of s1 "A1") "abcdXefghijlink")
  (define revs (filter rev? (para-kids (para-ref s1 "A1"))))
  (check-equal? (map rev-kind revs) '(ins ins del))
  (check-equal? (length (remove-duplicates (map rev-id revs))) 3 "the second half of the insertion has a fresh id")
  (check-true (saved-equal? s1))
  (check-equal? (text-of (op1 insert-text st '("A1" . 7) "X") "A1") "abcdefXghijlink" "nearer the start: before the deletion")
  (check-equal? (text-of (op1 insert-text st '("A1" . 9) "X") "A1") "abcdefghijXlink" "nearer the end: after it")
  (check-equal? (text-of (op1 insert-text st '("A1" . 8) "X") "A1") "abcdefghijXlink" "a tie goes after")
  (define s3 (op1 insert-text st '("A1" . 12) "Z"))
  (check-equal? (text-of s3 "A1") "abcdefghijliZnk")
  (check-true (wrap? (last (para-kids (para-ref s3 "A1")))) "still inside the one hyperlink"))

(test-case "insert-text: never inside a field; at its edges it goes outside, so the field stays whole"
  (define st (st-of (p "A1" (r "a ") (field "12") (r " b"))))
  (check-equal? (text-of st "A1") "a 12 b")
  (check-true (refused? (lambda () (insert-text st '("A1" . 3) "x"))) "between the result's characters")
  (define before (op1 insert-text st '("A1" . 2) "x"))
  (check-equal? (text-of before "A1") "a x12 b")
  (check-true (regexp-match? #rx"a x</w:t></w:r><w:r><w:fldChar" (para-xml before "A1")) "in the run before the field")
  (define after (op1 insert-text st '("A1" . 4) "y"))
  (check-equal? (text-of after "A1") "a 12y b")
  (check-true (regexp-match? #rx"fldCharType=\"end\"/></w:r><w:r><w:t[^>]*>y</w:t></w:r><w:r><w:t[^>]*> b" (para-xml after "A1"))
              "a run of its own after the field's end")
  (check-true (saved-equal? before))
  (check-true (saved-equal? after)))

(test-case "offsets are the projection's: inserting at every offset of a rich paragraph splices the shown text"
  (define body (p "A1" "<w:bookmarkStart w:id=\"90\" w:name=\"b\"/>" (r "one") "<w:r><w:tab/><w:t>two</w:t><w:br/><w:t>3</w:t></w:r>"
                  "<w:commentRangeStart w:id=\"70\"/>" (r "four") "<w:commentRangeEnd w:id=\"70\"/><w:r><w:commentReference w:id=\"70\"/></w:r>"
                  (ins 5 "A" (r "five")) (del 6 "A" "six") (field "12")
                  "<w:hyperlink w:anchor=\"t\">" (r "seven") "</w:hyperlink>" "<w:bookmarkEnd w:id=\"90\"/>"))
  (define st (st-of body))
  (define len (paragraph-length (para-ref st "A1")))
  (define shown (text-of st "A1"))
  (check-equal? len (string-length shown) "paragraph-length counts as the projection does")
  (check-equal? len 27)
  (for ([o (in-range 0 (add1 len))])
    (define out (with-handlers ([exn:fail:docx-op? (lambda (e) #f)]) (op1 insert-text st (cons "A1" o) "#")))
    (cond
      [(= o 21) (check-false out "inside the field's result")]
      [else
       (check-true (and out #t) (format "accepted at ~a" o))
       (define now (text-of out "A1"))
       (if (memv o '(18 19))
           (check-true (for/or ([k (in-range 0 (add1 len))]) (equal? now (string-append (substring shown 0 k) "#" (substring shown k))))
                       (format "inside the deletion at ~a: moved to an edge" o))
           (check-equal? now (string-append (substring shown 0 o) "#" (substring shown o)) (format "exact at ~a" o)))
       (check-true (saved-equal? out) (format "saved at offset ~a" o))])))

;; ---- delete-range -----------------------------------------------------------------------------

(test-case "delete-range: inside one paragraph, across runs and wrappers; empty wrappers go, markers stay"
  (define st (st-of (p "A1" "<w:bookmarkStart w:id=\"90\" w:name=\"b\"/>" (r "abc" "<w:i/>") (ins 5 "J" (r "def")) (r "ghi")
                       "<w:bookmarkEnd w:id=\"90\"/>")))
  (check-equal? (text-of st "A1") "abcdefghi")
  (define s1 (op1 delete-range st '(("A1" . 2) . ("A1" . 7))))
  (check-equal? (text-of s1 "A1") "abhi")
  (define s2 (op1 delete-range st '(("A1" . 3) . ("A1" . 6))))
  (check-equal? (text-of s2 "A1") "abcghi")
  (check-false (for/or ([k (in-list (para-kids (para-ref s2 "A1")))]) (rev? k)) "the emptied w:ins is gone")
  (check-true (regexp-match? #rx"bookmarkStart.*bookmarkEnd" (para-xml s2 "A1")) "the bookmark stays")
  (define s3 (op1 delete-range st '(("A1" . 0) . ("A1" . 9))))
  (check-equal? (text-of s3 "A1") "")
  (check-true (regexp-match? #rx"bookmarkStart.*bookmarkEnd" (para-xml s3 "A1")))
  (check-true (andmap saved-equal? (list s1 s2 s3)))
  (define-values (same c) (delete-range st '(("A1" . 4) . ("A1" . 4))))
  (check-eq? same st))

(test-case "delete-range: a range holding a whole field deletes it; one that cuts through it is refused"
  (define st (st-of (p "A1" (r "ab ") (field "12") (r " cd"))))
  (check-equal? (text-of st "A1") "ab 12 cd")
  (define whole (op1 delete-range st '(("A1" . 2) . ("A1" . 6))))
  (check-equal? (text-of whole "A1") "abcd")
  (check-false (regexp-match? #rx"fldChar|instrText" (para-xml whole "A1")) "code and result both gone")
  (check-true (refused? (lambda () (delete-range st '(("A1" . 4) . ("A1" . 7))))) "starts inside the result")
  (check-true (refused? (lambda () (delete-range st '(("A1" . 1) . ("A1" . 4))))) "ends inside the result")
  (check-equal? (text-of (op1 delete-range st '(("A1" . 0) . ("A1" . 3))) "A1") "12 cd" "up to the field's edge only")
  (check-true (saved-equal? whole)))

(test-case "delete-range: across paragraphs the later one survives with the earlier one's head in front"
  (define st (st-of (string-append (p "A1" #:ppr "<w:jc w:val=\"left\"/>" (r "first part"))
                                   (p "B2" (r "middle"))
                                   (p "C3" #:ppr "<w:jc w:val=\"right\"/>" (r "last part")))))
  (define-values (s c) (delete-range st '(("A1" . 5) . ("C3" . 5))))
  (check-equal? (texts s) '(("C3" . "firstpart")))
  (check-equal? (changes-changed c) '("C3"))
  (check-equal? (changes-removed c) '("A1" "B2"))
  (check-true (regexp-match? #rx"w:val=\"right\"" (para-xml s "C3")) "the surviving mark's properties")
  (check-true (saved-equal? s))
  (define s2 (op1 delete-range st '(("A1" . 10) . ("B2" . 0))))
  (check-equal? (texts s2) '(("B2" . "first partmiddle") ("C3" . "last part")) "the join is a delete from one end to the next start"))

(test-case "delete-range: refuses a range that leaves a table"
  (define st (st-of (string-append (p "A1" (r "before"))
                                   "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/></w:tblGrid><w:tr><w:tc>" (p "T1" (r "cell")) "</w:tc></w:tr></w:tbl>"
                                   (p "Z9" (r "after")))))
  (check-true (refused? (lambda () (delete-range st '(("A1" . 2) . ("Z9" . 2))))))
  (check-true (refused? (lambda () (delete-range st '(("T1" . 2) . ("Z9" . 2))))))
  (check-equal? (text-of (op1 delete-range st '(("T1" . 1) . ("T1" . 3))) "T1") "cl"))

;; ---- split and join ---------------------------------------------------------------------------

(test-case "split-paragraph: the first half keeps the id; the new paragraph has a fresh w14:paraId; the section break moves on"
  (define st (st-of (p "A1" #:ppr (string-append "<w:pStyle w:val=\"Heading1\"/><w:jc w:val=\"center\"/>" sect) (r "Hello world"))))
  (define-values (s c) (split-paragraph st '("A1" . 5)))
  (check-equal? (map cdr (texts s)) '("Hello" " world"))
  (check-equal? (car (ids s)) "A1")
  (define new-id (cadr (ids s)))
  (check-true (regexp-match? #px"^[0-9A-F]{8}$" new-id))
  (check-equal? (changes-changed c) (list "A1" new-id))
  (check-equal? (cdr (assq 'w14:paraId (para-attrs (para-ref s new-id)))) new-id "written, so it survives a save")
  (check-false (regexp-match? #rx"sectPr" (para-xml s "A1")))
  (check-true (regexp-match? #rx"sectPr" (para-xml s new-id)))
  (check-true (regexp-match? #rx"Heading1" (para-xml s "A1")) "the properties are copied")
  (check-true (saved-equal? s))
  (define s2 (op1 split-paragraph s '("A1" . 0)))
  (check-equal? (map cdr (texts s2)) '("" "Hello" " world"))
  (check-equal? (length (remove-duplicates (ids s2))) 3))

(test-case "split-paragraph: without w14 the new id is rdN; a deletion goes whole to its edge; an insertion splits"
  (define st (st-of (p* (r "ab")) #:w14? #f))
  (define s (op1 split-paragraph st '("rd1" . 1)))
  (check-equal? (map car (texts s)) '("rd1" "rd2"))
  (define st2 (st-of (p "A1" (ins 5 "J" (r "cdef")) (del 6 "J" "gh"))))
  (define s2 (op1 split-paragraph st2 '("A1" . 2)))
  (check-equal? (map cdr (texts s2)) '("cd" "efgh"))
  (check-true (saved-equal? s2))
  (define s3 (op1 split-paragraph st2 '("A1" . 5)))
  (check-equal? (map cdr (texts s3)) '("cdefgh" "") "inside the deletion, a tie goes after it")
  (check-true (saved-equal? s3)))

(test-case "join-paragraphs: the later paragraph survives with its id and properties; refuses at a section end and at the last paragraph"
  (define st (st-of (string-append (p "A1" #:ppr "<w:jc w:val=\"left\"/>" (r "one ")) (p "B2" #:ppr "<w:jc w:val=\"right\"/>" (r "two"))
                                   (p "C3" #:ppr sect (r "three")) (p "D4" (r "four")))))
  (define-values (s c) (join-paragraphs st "A1"))
  (check-equal? (texts s) '(("B2" . "one two") ("C3" . "three") ("D4" . "four")))
  (check-equal? (changes-removed c) '("A1"))
  (check-equal? (changes-changed c) '("B2"))
  (check-true (regexp-match? #rx"w:val=\"right\"" (para-xml s "B2")))
  (check-true (refused? (lambda () (join-paragraphs st "C3"))) "C3 ends a section")
  (check-true (refused? (lambda () (join-paragraphs st "D4"))) "nothing follows")
  (check-true (saved-equal? s)))

;; ---- properties -------------------------------------------------------------------------------

(test-case "set-run-property: splits runs at the edges, puts new children in schema order, #f removes, equal is no change"
  (define st (st-of (p "A1" (r "Hello world" "<w:i/><w:sz w:val=\"24\"/>"))))
  (define s1 (op1 set-run-property st '(("A1" . 6) . ("A1" . 11)) 'w:b '()))
  (check-equal? (text-of s1 "A1") "Hello world")
  (define runs (filter run? (para-kids (para-ref s1 "A1"))))
  (check-equal? (map run-text runs) '("Hello " "world"))
  (check-equal? (map x-name (x-kids (run-rpr (second runs)))) '(w:b w:i w:sz) "bold first: schema order")
  (define s2 (op1 set-run-property s1 '(("A1" . 6) . ("A1" . 11)) 'w:color "C00000"))
  (check-equal? (map x-name (x-kids (run-rpr (second (filter run? (para-kids (para-ref s2 "A1"))))))) '(w:b w:i w:color w:sz))
  (define s3 (op1 set-run-property s2 '(("A1" . 0) . ("A1" . 11)) 'w:b #f))
  (check-false (for/or ([r* (in-list (filter run? (para-kids (para-ref s3 "A1"))))]) (x-kid (run-rpr r*) 'w:b)))
  (define-values (same c) (set-run-property s3 '(("A1" . 0) . ("A1" . 11)) 'w:b #f))
  (check-eq? same s3 "removing what is not there changes nothing")
  (define s4 (op1 set-run-property s3 '(("A1" . 2) . ("A1" . 4)) 'w:b '((w:val . "0"))))
  (check-true (regexp-match? #rx"w:b w:val=\"0\"" (para-xml s4 "A1")))
  (check-true (andmap saved-equal? (list s1 s2 s3 s4))))

(test-case "set-run-property over several paragraphs touches only the range and never the text"
  (define st (st-of (string-append (p "A1" (r "aaa")) (p "B2" (r "bbb")) (p "C3" (r "ccc")))))
  (define-values (s c) (set-run-property st '(("A1" . 1) . ("C3" . 2)) 'w:b '()))
  (check-equal? (changes-changed c) '("A1" "B2" "C3"))
  (check-equal? (map cdr (texts s)) '("aaa" "bbb" "ccc"))
  (check-true (regexp-match? #rx"<w:r><w:rPr><w:b/></w:rPr><w:t[^>]*>bbb" (para-xml s "B2")))
  (define-values (s0 c0) (set-run-property st '(("B2" . 1) . ("B2" . 1)) 'w:b '()))
  (check-eq? s0 st "an empty range formats nothing"))

(test-case "set-paragraph-property, apply-style and set-list-level"
  (define st (st-of (string-append (p "A1" #:ppr "<w:pStyle w:val=\"Body\"/><w:spacing w:after=\"0\"/><w:rPr><w:b/></w:rPr>" (r "one"))
                                   (p "B2" (r "two")) (p "C3" (r "three")))))
  (define s1 (op1 set-paragraph-property st "A1" 'w:jc "center"))
  (check-equal? (map x-name (x-kids (para-ppr (para-ref s1 "A1")))) '(w:pStyle w:spacing w:jc w:rPr) "jc between spacing and rPr")
  (define s2 (op1 apply-style s1 '("B2" "C3") "Heading1"))
  (check-true (regexp-match? #rx"<w:pStyle w:val=\"Heading1\"/>" (para-xml s2 "C3")))
  (define s3 (op1 apply-style s2 '(("B2" . 0) . ("B2" . 3)) "Strong"))
  (check-true (regexp-match? #rx"<w:rStyle w:val=\"Strong\"/>" (para-xml s3 "B2")))
  (define s4 (op1 set-list-level s3 '("B2" "C3") 3 1))
  (check-true (regexp-match? #rx"<w:numPr><w:ilvl w:val=\"1\"/><w:numId w:val=\"3\"/></w:numPr>" (para-xml s4 "C3")))
  (define s5 (op1 set-list-level s4 "C3" #f 2))
  (check-true (regexp-match? #rx"<w:ilvl w:val=\"2\"/><w:numId w:val=\"3\"/>" (para-xml s5 "C3")) "a level change keeps the list")
  (define s6 (op1 set-list-level s5 "C3" #f #f))
  (check-false (regexp-match? #rx"numPr" (para-xml s6 "C3")) "level #f takes the paragraph out of the list")
  (check-true (andmap saved-equal? (list s1 s2 s3 s4 s5 s6)))
  (check-true (refused? (lambda () (set-paragraph-property st "nope" 'w:jc "left"))))
  (check-true (refused? (lambda () (set-paragraph-property st "A1" 'w:jc 42)))))

;; ---- comments ---------------------------------------------------------------------------------

(test-case "add-comment: creates the part, its relationship and content type; a second comment reuses them; undo removes them"
  (define st (st-of (string-append (p "A1" (r "The fee is fifty dollars.")) (p "B2" (r "Second.")))))
  (check-equal? (docx-comments (d-of st)) '())
  (define-values (s1 c1) (add-comment st '(("A1" . 4) . ("A1" . 7)) "Is this right?" #:author "Pat Lee" #:date "2026-10-18T09:00:00Z"))
  (check-equal? (changes-changed c1) '("A1"))
  (define cs (docx-comments (reload s1)))
  (check-equal? (length cs) 1)
  (check-equal? (comment-author (car cs)) "Pat Lee")
  (check-equal? (comment-initials (car cs)) "PL")
  (check-equal? (comment-text (car cs)) "Is this right?")
  (check-equal? (comment-anchor (car cs)) "fee")
  (check-equal? (comment-date (car cs)) "2026-10-18T09:00:00Z")
  (check-not-false (member "word/comments.xml" (package-names (edit-state->package s1))))
  (check-true (regexp-match? #rx"comments[+]xml" (bytes->string/utf-8 (package-ref (edit-state->package s1) "[Content_Types].xml"))))
  (define-values (s2 c2) (add-comment s1 '(("A1" . 0) . ("B2" . 3)) "Two lines\nhere" #:author "Sam Wu"))
  (check-equal? (changes-changed c2) '("A1" "B2"))
  (define cs2 (docx-comments (reload s2)))
  (check-equal? (map comment-text cs2) '("Is this right?" "Two lines\nhere"))
  (check-equal? (length (remove-duplicates (map comment-id cs2))) 2 "distinct ids")
  (check-equal? (comment-anchor (cadr cs2)) "The fee is fifty dollars.\nSec")
  (check-equal? (length (filter (lambda (n) (string=? n "word/comments.xml")) (package-names (edit-state->package s2)))) 1)
  (define-values (u cu) (undo s2))
  (check-equal? (length (docx-comments (d-of u))) 1)
  (define-values (u2 cu2) (undo u))
  (check-equal? (docx-comments (d-of u2)) '() "the comments part is part of the snapshot")
  (check-equal? (edit-state->bytes u2) (docx->bytes (d-of st)) "undone to the original package"))

(test-case "add-comment: a point comment, and a document that already has a comments part"
  (define existing (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n"
                                  "<w:comments " plain-namespaces "><w:comment w:id=\"1\" w:author=\"Old\" w:date=\"2026-01-01T00:00:00Z\" w:initials=\"O\">"
                                  "<w:p><w:r><w:t>earlier note</w:t></w:r></w:p></w:comment></w:comments>"))
  (define st (st-of (p "A1" "<w:commentRangeStart w:id=\"1\"/>" (r "abc") "<w:commentRangeEnd w:id=\"1\"/><w:r><w:commentReference w:id=\"1\"/></w:r>")
                    #:parts (list (cons "word/comments.xml" existing))))
  (define-values (s sc) (add-comment st '(("A1" . 2) . ("A1" . 2)) "here" #:author "New Person"))
  (define cs (docx-comments (reload s)))
  (check-equal? (map comment-text cs) '("earlier note" "here"))
  (check-equal? (comment-anchor (cadr cs)) "" "a comment on a point anchors no text")
  (check-equal? (map comment-id cs) '("1" "2"))
  (check-true (regexp-match? #rx"xmlns:w14" (bytes->string/utf-8 (package-ref (edit-state->package s) "word/comments.xml")))
              "w14 declared where the new paragraph ids use it"))

;; ---- accept and reject ------------------------------------------------------------------------

(define revised
  (string-append (p "P1" (r "keep ") (ins 5 "A" (r "added ")) (del 6 "B" "gone "))
                 (p "P2" (ins 7 "A" (r "later")) (del 8 "B" "!"))))

(test-case "accept and reject: all, by author, and by range (only the revisions the range touches)"
  (define st (st-of revised))
  (check-equal? (text-of st "P1") "keep added gone ")
  (define a1 (op1 accept st '(("P1" . 0) . ("P1" . 16))))
  (check-equal? (text-of a1 "P1") "keep added ")
  (check-equal? (map revision-kind (list-revisions (docx-body (d-of a1)))) '(ins del) "P2 keeps its revisions")
  (define r1 (op1 reject st '(("P1" . 0) . ("P1" . 16))))
  (check-equal? (text-of r1 "P1") "keep gone ")
  (check-false (regexp-match? #rx"delText" (para-xml r1 "P1")) "a rejected deletion's text is text again")
  (define point (op1 accept st '(("P1" . 7) . ("P1" . 7))))
  (check-equal? (map revision-kind (list-revisions (docx-body (d-of point)))) '(del ins del) "a point touches one revision")
  (define by-a (op1 accept st '(author . "A")))
  (check-equal? (map revision-author (list-revisions (docx-body (d-of by-a)))) '("B" "B"))
  (define all (op1 reject st 'all))
  (check-equal? (text-of all "P1") "keep gone ")
  (check-equal? (list-revisions (docx-body (d-of all))) '())
  (define-values (u cu) (undo all))
  (check-equal? (d-of u) (d-of st))
  (check-true (andmap saved-equal? (list a1 r1 point by-a all))))

(test-case "accept: a paragraph mark's deletion joins the paragraphs, as revisions.rkt resolves it"
  (define st (st-of (string-append (p "A1" #:ppr "<w:rPr><w:del w:id=\"4\" w:author=\"B\" w:date=\"2026-10-01T00:00:00Z\"/></w:rPr>" (r "one "))
                                   (p "B2" (r "two")))))
  (define-values (s c) (accept st '(("A1" . 0) . ("A1" . 4))))
  (check-equal? (texts s) '(("B2" . "one two")))
  (check-equal? (changes-removed c) '("A1"))
  (check-true (saved-equal? s)))

;; ---- the log ----------------------------------------------------------------------------------

(test-case "undo, redo, versions and groups"
  (define st (st-of (string-append (p "A1" (r "abc")) (p "B2" (r "def")))))
  (define s1 (op1 insert-text st '("A1" . 3) "!"))
  (define s2 (op1 insert-text s1 '("B2" . 0) "?"))
  (check-equal? (map edit-state-version (list st s1 s2)) '(0 1 2))
  (define-values (u1 c1) (undo s2))
  (check-equal? (d-of u1) (d-of s1))
  (check-equal? (changes-changed c1) '("B2"))
  (check-equal? (edit-state-version u1) 3 "undo makes earlier anchors stale too")
  (define-values (r1 c2) (redo u1))
  (check-equal? (d-of r1) (d-of s2))
  (define-values (u0 c0) (undo (op1 undo (op1 undo r1))))
  (check-equal? (d-of u0) (d-of st) "nothing left to undo")
  (check-false (edit-state-can-undo? u0))
  (check-true (edit-state-can-redo? u0))
  (define s3 (op1 insert-text u0 '("A1" . 0) "x"))
  (check-false (edit-state-can-redo? s3) "a new operation clears redo")
  ;; a group is one step
  (define-values (g gc) (edit-group st (lambda (s)
                                         (let*-values ([(a ca) (insert-text s '("A1" . 3) "1")]
                                                       [(b cb) (insert-text a '("A1" . 4) "2")]
                                                       [(c cc) (split-paragraph b '("A1" . 2))])
                                           (values c (merge-changes ca (merge-changes cb cc)))))))
  (check-equal? (edit-state-version g) 1)
  (check-equal? (length (edit-state-undo g)) 1)
  (check-equal? (map cdr (texts g)) '("ab" "c12" "def"))
  (check-equal? (length (changes-changed gc)) 2)
  (check-equal? (d-of (op1 undo g)) (d-of st))
  (define-values (ng ngc) (edit-group st (lambda (s) (values s no-changes))))
  (check-eq? ng st "an empty group is no step"))

(test-case "the track-mode hook: an operation with no handler is refused; one with a handler runs it"
  (define st (st-of (p "A1" (r "abc"))))
  (define tracked (set-tracking st (hash)))
  (check-true (refused? (lambda () (insert-text tracked '("A1" . 0) "x"))))
  (define calls '())
  (define handled (set-tracking st (hash 'insert-text (lambda (s loc text) (set! calls (list loc text)) (values s no-changes)))))
  (define-values (s c) (insert-text handled '("A1" . 1) "x"))
  (check-equal? calls '(("A1" . 1) "x"))
  (check-true (refused? (lambda () (delete-range handled '(("A1" . 0) . ("A1" . 1))))))
  (check-eq? (edit-state-docx (op1 insert-text (set-tracking handled #f) '("A1" . 0) "")) (d-of st)))

;; ---- random documents and operations ----------------------------------------------------------

(define words '("the" "Party" "shall" "pay" "fee" "within" "thirty" "days" "notice" "of" "Agreement" "Company"
                "terminate" "breach" "cure" "Section" "1.01" "(a)" "Affiliate" "means," "and" "or" "not"))
(define (pick lst) (list-ref lst (random (length lst))))
(define (rand-words n) (string-join (for/list ([i (in-range n)]) (pick words)) " "))
(define rprs '("" "<w:b/>" "<w:i/>" "<w:u w:val=\"single\"/>" "<w:i/><w:color w:val=\"FF0000\"/>" "<w:rStyle w:val=\"Strong\"/>"))
(define pprs '("" "<w:jc w:val=\"both\"/>" "<w:jc w:val=\"center\"/>" "<w:ind w:left=\"720\"/>" "<w:pStyle w:val=\"Heading1\"/>"
               "<w:pStyle w:val=\"Body\"/><w:spacing w:after=\"120\"/>"))
(define counter 0)
(define (next-n!) (set! counter (add1 counter)) counter)
(define comment-ids '())
(define (para-id-string n) (let ([h (string-upcase (number->string (+ #x10000000 n) 16))]) h))

(define (rand-run)
  (case (random 8)
    [(0) (format "<w:r><w:tab/><w:t xml:space=\"preserve\">~a</w:t></w:r>" (rand-words 2))]
    [(1) (format "<w:r><w:t xml:space=\"preserve\">~a</w:t><w:br/><w:t xml:space=\"preserve\">~a</w:t></w:r>" (rand-words 2) (rand-words 1))]
    [else (r (string-append (rand-words (add1 (random 4))) " ") (pick rprs))]))

(define (rand-kid)
  (define n (+ 100 (next-n!)))
  (case (random 14)
    [(0) (ins n (pick '("A" "B")) (rand-run))]
    [(1) (del n (pick '("A" "B")) (rand-words 2))]
    [(2) (format "<w:hyperlink w:anchor=\"t~a\">~a</w:hyperlink>" n (rand-run))]
    [(3) (format "<w:bookmarkStart w:id=\"~a\" w:name=\"b~a\"/>~a<w:bookmarkEnd w:id=\"~a\"/>" n n (rand-run) n)]
    [(4) (set! comment-ids (cons n comment-ids))
         (format "<w:commentRangeStart w:id=\"~a\"/>~a<w:commentRangeEnd w:id=\"~a\"/><w:r><w:commentReference w:id=\"~a\"/></w:r>" n (rand-run) n n)]
    [(5) (field (number->string (random 100)))]
    [else (rand-run)]))

(define (rand-para)
  (define n (next-n!))
  (define mark (if (zero? (random 8)) (format "<w:rPr><w:ins w:id=\"~a\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"/></w:rPr>" (+ 100 (next-n!))) ""))
  (apply p (para-id-string n) #:ppr (string-append (pick pprs) mark)
         (for/list ([i (in-range (add1 (random 4)))]) (rand-kid))))

(define (rand-table)
  (string-append "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid>"
                 (string-append* (for/list ([row (in-range (add1 (random 2)))])
                                   (string-append "<w:tr><w:tc>" (rand-para) "</w:tc><w:tc>" (rand-para) (rand-para) "</w:tc></w:tr>")))
                 "</w:tbl>"))

(define (rand-document)
  (set! counter 0)
  (set! comment-ids '())
  (define blocks (for/list ([i (in-range (+ 2 (random 5)))]) (if (zero? (random 6)) (rand-table) (rand-para))))
  (define body (string-append (string-append* blocks) (rand-para) sect))
  (values body
          (if (null? comment-ids)
              '()
              (list (cons "word/comments.xml"
                          (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n<w:comments " plain-namespaces ">"
                                         (string-append* (for/list ([id (in-list (reverse comment-ids))])
                                                           (format "<w:comment w:id=\"~a\" w:author=\"Rev\" w:date=\"2026-01-01T00:00:00Z\" w:initials=\"R\"><w:p><w:r><w:t>note ~a</w:t></w:r></w:p></w:comment>" id id)))
                                         "</w:comments>"))))))

(define (all-paras st) (all-paragraphs (docx-body (d-of st))))
(define (rand-loc ps) (let ([q (pick ps)]) (cons (para-id q) (random (add1 (paragraph-length q))))))
(define (rand-range ps)
  (define i (random (length ps)))
  (define j (min (sub1 (length ps)) (+ i (if (zero? (random 3)) (random 3) 0))))
  (define a (let ([q (list-ref ps i)]) (random (add1 (paragraph-length q)))))
  (define b (let ([q (list-ref ps j)]) (random (add1 (paragraph-length q)))))
  (define-values (a* b*) (if (and (= i j) (> a b)) (values b a) (values a b)))
  (cons (cons (para-id (list-ref ps i)) a*) (cons (para-id (list-ref ps j)) b*)))

(define (splice s k t) (string-append (substring s 0 k) t (substring s k)))
(define (drop-ids lst ids) (filter (lambda (e) (not (member (car e) ids))) lst))

;; One random step: (values description (state -> (values state changes)) oracle), where the oracle
;; takes the texts before and after (alists id -> shown text) and the state before.
(define (rand-step st)
  (define ps (all-paras st))
  (case (random 15)
    [(0 1 2)
     (define loc (rand-loc ps))
     (define t (pick (list (rand-words 1) "a\tb" "x" " ")))
     (values 'insert (lambda (s) (insert-text s loc t))
             (lambda (before after)
               (define old (cdr (assoc (car loc) before)))
               (define new (cdr (assoc (car loc) after)))
               (and (equal? (map car before) (map car after))
                    (equal? (drop-ids before (list (car loc))) (drop-ids after (list (car loc))))
                    (or (equal? new (splice old (cdr loc) t))
                        (and (regexp-match? #rx"<w:del " (para-xml* st (car loc)))
                             (for/or ([k (in-range (add1 (string-length old)))]) (equal? new (splice old k t))))))))]
    [(3 4)
     (define rg (rand-range ps))
     (define a (car rg))
     (define b (cdr rg))
     (values 'delete (lambda (s) (delete-range s rg))
             (lambda (before after)
               (cond
                 [(equal? (car a) (car b))
                  (define old (cdr (assoc (car a) before)))
                  (and (equal? (map car before) (map car after))
                       (equal? (cdr (assoc (car a) after)) (string-append (substring old 0 (cdr a)) (substring old (cdr b)))))]
                 [else
                  (define order (map car before))
                  (define span (take (drop order (index-of order (car a))) (add1 (- (index-of order (car b)) (index-of order (car a))))))
                  (and (equal? (map car after) (filter (lambda (i) (or (equal? i (car b)) (not (member i span)))) order))
                       (equal? (cdr (assoc (car b) after))
                               (string-append (substring (cdr (assoc (car a) before)) 0 (cdr a))
                                              (substring (cdr (assoc (car b) before)) (cdr b)))))])))]
    [(5)
     (define loc (rand-loc ps))
     (values 'split (lambda (s) (split-paragraph s loc))
             (lambda (before after)
               (define i (index-of (map car after) (car loc)))
               (and i
                    (= (length after) (add1 (length before)))
                    (not (assoc (car (list-ref after (add1 i))) before))
                    (equal? (string-append (cdr (list-ref after i)) (cdr (list-ref after (add1 i)))) (cdr (assoc (car loc) before))))))]
    [(6)
     (define id (para-id (pick ps)))
     (values 'join (lambda (s) (join-paragraphs s id))
             (lambda (before after)
               (define i (index-of (map car before) id))
               (define b (list-ref before (add1 i)))
               (equal? after (append (take before i) (list (cons (car b) (string-append (cdr (list-ref before i)) (cdr b)))) (drop before (+ i 2))))))]
    [(7)
     (define rg (rand-range ps))
     (define choice (pick (list (cons 'w:b '()) (cons 'w:b #f) (cons 'w:i '()) (cons 'w:color "00FF00")
                                (cons 'w:u '((w:val . "double"))) (cons 'w:sz "28") (cons 'w:highlight "yellow"))))
     (define name (car choice))
     (define value (cdr choice))
     (values 'run-property (lambda (s) (set-run-property s rg name value)) same-texts)]
    [(8)
     (define target (if (zero? (random 2)) (para-id (pick ps)) (rand-range ps)))
     (define choice (pick (list (cons 'w:jc "right") (cons 'w:keepNext '()) (cons 'w:ind '((w:left . "360"))) (cons 'w:jc #f))))
     (define name (car choice))
     (define value (cdr choice))
     (values 'paragraph-property (lambda (s) (set-paragraph-property s target name value)) same-texts)]
    [(9)
     (define target (if (zero? (random 2)) (list (para-id (pick ps))) (rand-range ps)))
     (values 'style (lambda (s) (apply-style s target (pick '("Heading2" "Strong" "Body")))) same-texts)]
    [(10)
     (define target (list (para-id (pick ps))))
     (define level (pick '(0 1 2 #f)))
     (values 'list (lambda (s) (set-list-level s target 7 level)) same-texts)]
    [(11)
     (define rg (rand-range ps))
     (values 'comment (lambda (s) (add-comment s rg "A remark." #:author "Rand Om" #:date "2026-10-18T10:00:00Z")) same-texts)]
    [(12)
     (define target (pick (list 'all (cons 'author "A") (rand-range ps))))
     (values 'accept (lambda (s) (accept s target)) (resolve-oracle st target 'accepted))]
    [else
     (define target (pick (list 'all (cons 'author "B") (rand-range ps))))
     (values 'reject (lambda (s) (reject s target)) (resolve-oracle st target 'original))]))

(define (para-xml* st id) (para-xml st id))
(define (same-texts before after) (equal? before after))
;; Resolving everything leaves the text of the other view. (A last paragraph whose mark was inserted
;; keeps its mark, as revisions.rkt documents: only the revision is cleared, so a final newline may differ.)
(define (resolve-oracle st target view)
  (lambda (before after)
    (or (not (eq? target 'all))
        (let* ([after-st (op1 (if (eq? view 'accepted) accept reject) st 'all)]
               [trim (lambda (s) (string-trim s "\n" #:left? #f))])
          (equal? (trim (document-text (d-of after-st) #:view 'all)) (trim (document-text (d-of st) #:view view)))))))

(define (para-table st) (for/hash ([q (in-list (all-paras st))]) (values (para-id q) q)))

(define (check-random-run seed n-ops)
  (random-seed seed)
  (define-values (body parts) (rand-document))
  (define original-bytes (docx-bytes body #:parts parts))
  (define d0 (open-docx original-bytes))
  (define pkg0 (read-package original-bytes))
  (define touched (make-hash))
  (define applied (make-hash))
  (define history
    (for/fold ([hist (list (make-edit-state d0))]) ([i (in-range n-ops)])
      (define st (car hist))
      (define-values (name step oracle) (rand-step st))
      (define result
        (with-handlers ([exn:fail:docx-op? (lambda (e) #f)])
          (call-with-values (lambda () (step st)) cons)))
      (cond
        [(not result) hist]
        [else
         (define st2 (car result))
         (define ch (cdr result))
         (unless (eq? st2 st) (hash-update! applied name add1 0))
         (define label (format "seed ~a op ~a ~a" seed i name))
         ;; every paragraph that differs is reported; every report is true
         (define old (para-table st))
         (define new (para-table st2))
         (for ([(id q) (in-hash new)] #:unless (equal? q (hash-ref old id #f)))
           (unless (member id (changes-changed ch)) (fail (format "~a: ~a changed and not reported" label id))))
         (for ([id (in-list (changes-changed ch))]) (unless (hash-ref new id #f) (fail (format "~a: ~a reported changed but is gone" label id))))
         (for ([id (in-hash-keys old)] #:unless (hash-has-key? new id))
           (unless (member id (changes-removed ch)) (fail (format "~a: ~a removed and not reported" label id))))
         (for ([id (in-list (append (changes-changed ch) (changes-removed ch)))]) (hash-set! touched id #t))
         ;; offsets agree with the projection, paragraph by paragraph
         (for ([pv (in-list (pvs (d-of st2)))])
           (check-equal? (paragraph-length (hash-ref new (para-view-id pv))) (string-length (para-view-text pv)) (string-append label " width")))
         ;; the text laws
         (check-true (and (oracle (texts st) (texts st2)) #t) (string-append label " text"))
         ;; save and reload equal the model
         (check-true (saved-equal? st2) (string-append label " save and reload"))
         (if (eq? st2 st) hist (cons st2 hist))])))
  ;; undoing each gives the previous model
  (let loop ([hist history])
    (when (pair? (cdr hist))
      (define-values (u c) (undo (car hist)))
      (check-equal? (edit-state-docx u) (edit-state-docx (cadr hist)) (format "seed ~a: undo gives the previous model" seed))
      (define-values (rd c2) (redo u))
      (check-equal? (edit-state-docx rd) (edit-state-docx (car hist)) (format "seed ~a: redo gives it back" seed))
      (loop (cons u (cddr hist)))))
  (define final (car history))
  ;; parts the operations never touch are byte-identical; paragraphs they never touched are equal
  (define pkg1 (edit-state->package final))
  (for ([pt (in-list (pkg-parts pkg0))]
        #:unless (member (part-name pt) '("word/document.xml" "word/comments.xml" "[Content_Types].xml" "word/_rels/document.xml.rels")))
    (check-equal? (package-ref pkg1 (part-name pt)) (part-data pt) (format "seed ~a: ~a untouched" seed (part-name pt))))
  (unless (hash-ref applied 'comment #f)
    (for ([pt (in-list (pkg-parts pkg0))] #:unless (equal? (part-name pt) "word/document.xml"))
      (check-equal? (package-ref pkg1 (part-name pt)) (part-data pt) (format "seed ~a: ~a untouched without comments" seed (part-name pt)))))
  (define orig (para-table (make-edit-state d0)))
  (define fin (para-table final))
  (for ([(id q) (in-hash orig)] #:unless (hash-ref touched id #f))
    (check-equal? (hash-ref fin id #f) q (format "seed ~a: paragraph ~a was never touched" seed id))
    (check-true (canonical=? (block->x (hash-ref fin id)) (block->x q))))
  applied)

(test-case "random documents and operations: save and reload equal the model; undo gives the previous model; untouched parts round-trip"
  (define totals (make-hash))
  (for ([seed (in-range 60)])
    (define applied (check-random-run (+ 7000 seed) 30))
    (for ([(k v) (in-hash applied)]) (hash-update! totals k (lambda (n) (+ n v)) 0)))
  (for ([k '(insert delete split join run-property paragraph-property style list comment accept reject)])
    (check-true (> (hash-ref totals k 0) 5) (format "~a was exercised (~a)" k (hash-ref totals k 0)))))
