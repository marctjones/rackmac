#lang racket/base
;; The read view's projection: its invariants on every corpus document, and each kind of span,
;; anchor and suggestion on a document made for the purpose.
(require racket/list racket/runtime-path racket/string rackunit
         "../package.rkt" "../model.rkt" "../comments.rkt" "../numbering.rkt" "../projection.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

;; The projection's text with deleted spans dropped, and its one-character stand-ins written the
;; way the model's accepted text writes them.
(define (accepted-view pv)
  (define t (para-view-text pv))
  (define kept (string-append* (for/list ([s (para-view-spans pv)] #:unless (memq (span-status s) '(del moveFrom)))
                                 (substring t (span-start s) (span-end s)))))
  (string-replace (string-replace (string-replace kept object-char "") line-break-char "\n") page-break-char "\f"))

(test-case "every corpus document: spans tile the text, and accepting them gives the model's text"
  (for ([f (in-list (directory-list corpus-dir #:build? #t))] #:when (regexp-match? #rx"[.]docx$" (path->string f)))
    (define d (open-docx (path->string f)))
    (define pr (docx-projection d))
    (define pvs (projection-paragraphs (projection-blocks pr)))
    (define ps (all-paragraphs (docx-body d)))
    (check-equal? (length pvs) (length ps) (format "one view per paragraph in ~a" f))
    (for ([pv (in-list pvs)] [p (in-list ps)])
      (define spans (para-view-spans pv))
      (check-equal? (for/fold ([at 0]) ([s spans]) (and at (= (span-start s) at) (span-end s)))
                    (string-length (para-view-text pv)) "spans are contiguous from 0 to the end")
      (check-equal? (accepted-view pv) (para-text p) "dropping deleted spans gives the accepted text"))
    (for ([s (in-list (projection-suggestions pr))])
      (define pv (findf (lambda (v) (equal? (para-view-id v) (car (suggestion-start s)))) pvs))
      (check-true (and pv (<= 0 (cdr (suggestion-start s)) (string-length (para-view-text pv)))) "suggestions anchor inside their paragraph"))))

(test-case "the corpus redline: its changes and comments"
  (define pr (docx-projection (open-docx (path->string (build-path corpus-dir "pandoc-redline.docx")))))
  (check-equal? (map (lambda (s) (list (suggestion-author s) (suggestion-detail s) (suggestion-replacement s))) (projection-suggestions pr))
                '(("J. Roe" "Insertion" "one hundred thousand dollars ($100,000)") ("J. Roe" "Deletion" "")
                  ("A. Doe" "Insertion" "arising before the Effective Date") ("J. Roe" "Deletion" "")))
  (define pvs (projection-paragraphs (projection-blocks pr)))
  (for ([ac (in-list (projection-comments pr))])
    (define s (anchored-comment-start ac))
    (define e (anchored-comment-end ac))
    (check-equal? (car s) (car e) "these comments sit within one paragraph")
    (define pv (findf (lambda (v) (equal? (para-view-id v) (car s))) pvs))
    (check-equal? (substring (para-view-text pv) (cdr s) (cdr e)) (comment-anchor (anchored-comment-comment ac))
                  "the anchor covers exactly the commented text")))

(define (r text [rpr ""]) (format "<w:r>~a<w:t xml:space=\"preserve\">~a</w:t></w:r>" (if (string=? rpr "") "" (format "<w:rPr>~a</w:rPr>" rpr)) text))
(define (rev kind who text) (format "<w:~a w:id=\"1\" w:author=\"~a\" w:date=\"2026-10-0~aT00:00:00Z\">~a</w:~a>" kind who (if (equal? who "A") 1 2)
                                    (if (equal? kind "del") (format "<w:r><w:delText xml:space=\"preserve\">~a</w:delText></w:r>" text) (r text)) kind))
(define body
  (string-append
   "<w:p><w:pPr><w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/></w:numPr></w:pPr>"
   (r "Keep ") (r "bold" "<w:b/>") (r " ")
   "<w:ins w:id=\"2\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\">" (r "new ")
   "<w:del w:id=\"3\" w:author=\"B\" w:date=\"2026-10-02T00:00:00Z\"><w:r><w:delText>gone </w:delText></w:r></w:del></w:ins>"
   "<w:r><w:rPr><w:i/><w:rPrChange w:id=\"4\" w:author=\"C\" w:date=\"2026-10-03T00:00:00Z\"><w:rPr/></w:rPrChange></w:rPr><w:t>styled</w:t></w:r>"
   "<w:commentRangeStart w:id=\"0\"/>" (r " across")
   "</w:p>"
   "<w:p><w:pPr><w:jc w:val=\"center\"/><w:pPrChange w:id=\"5\" w:author=\"D\" w:date=\"2026-10-04T00:00:00Z\"><w:pPr/></w:pPrChange>"
   "<w:rPr><w:del w:id=\"6\" w:author=\"E\" w:date=\"2026-10-05T00:00:00Z\"/></w:rPr></w:pPr>"
   (r "two") "<w:commentRangeEnd w:id=\"0\"/>"
   "<w:r><w:tab/><w:t>a</w:t><w:br/><w:t>b</w:t><w:br w:type=\"page\"/><w:footnoteReference w:id=\"1\"/></w:r>"
   "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText> PAGE </w:instrText></w:r>"
   "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>" (r "7") "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r>"
   "<w:hyperlink r:id=\"rId9\">" (r " link") "</w:hyperlink>"
   "<w:r><w:commentReference w:id=\"1\"/></w:r>"
   "</w:p>"
   "<w:tbl><w:tr><w:trPr><w:ins w:id=\"7\" w:author=\"F\" w:date=\"2026-10-06T00:00:00Z\"/></w:trPr><w:tc><w:p>" (r "cell") "</w:p></w:tc></w:tr></w:tbl>"
   "<w:p>" (r "end") "</w:p>"))
(define numbering (string-append "<?xml version=\"1.0\"?><w:numbering " wml-namespaces "><w:abstractNum w:abstractNumId=\"0\"><w:lvl w:ilvl=\"0\">"
                                 "<w:start w:val=\"1\"/><w:numFmt w:val=\"upperRoman\"/><w:lvlText w:val=\"Article %1\"/></w:lvl></w:abstractNum>"
                                 "<w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))
(define comments (string-append "<?xml version=\"1.0\"?><w:comments " wml-namespaces ">"
                                "<w:comment w:id=\"0\" w:author=\"Roe\"><w:p><w:r><w:t>spans two paragraphs</w:t></w:r></w:p></w:comment>"
                                "<w:comment w:id=\"1\" w:author=\"Doe\"><w:p><w:r><w:t>only a reference</w:t></w:r></w:p></w:comment></w:comments>"))
(define d (open-docx (make-package (doc-xml body) #:parts (list (cons "word/numbering.xml" numbering) (cons "word/comments.xml" comments)))))
(define pr (docx-projection d))
(define pvs (projection-paragraphs (projection-blocks pr)))
(define p1 (first pvs))
(define p2 (second pvs))
(define (span-at pv i) (findf (lambda (s) (<= (span-start s) i) (< i (span-end s))) (para-view-spans pv)))

(test-case "text, labels and spans"
  (check-equal? (para-view-text p1) "Keep bold new gone styled across")
  (check-equal? (label-text (para-view-label p1)) "Article I")
  (check-true (hash-ref (span-props (span-at p1 5)) 'bold))
  (check-equal? (list (span-status (span-at p1 10)) (span-author (span-at p1 10))) '(ins "A"))
  (check-equal? (list (span-status (span-at p1 14)) (span-author (span-at p1 14))) '(del "B") "a deletion inside someone's insertion shows as theirs")
  (check-equal? (car (span-change (span-at p1 20))) "C")
  (check-equal? (para-view-mark p2) '(del "E" "2026-10-05T00:00:00Z"))
  (check-equal? (hash-ref (para-view-props p2) 'jc) "center"))

(test-case "run items are one character each; field codes hide and results show; links are marked"
  (define t (para-view-text p2))
  (check-equal? t (string-append "two\ta" line-break-char "b" page-break-char object-char "7 link"))
  (check-equal? (map span-kind (para-view-spans p2)) '(text tab text break text page object text text))
  (check-equal? (span-link (span-at p2 (sub1 (string-length t)))) "rId9"))

(test-case "comments: a range across paragraphs, and one with only a reference"
  (define acs (projection-comments pr))
  (check-equal? (anchored-comment-start (first acs)) (cons (para-view-id p1) 25))
  (check-equal? (anchored-comment-end (first acs)) (cons (para-view-id p2) 3))
  (check-equal? (anchored-comment-start (second acs)) (anchored-comment-end (second acs)) "zero-length at the reference")
  (check-equal? (anchored-comment-start (second acs)) (cons (para-view-id p2) (string-length (para-view-text p2)))))

(test-case "suggestions: one per change, with what it reads as once accepted"
  (check-equal? (for/list ([s (projection-suggestions pr)]) (list (suggestion-author s) (suggestion-detail s) (suggestion-replacement s)))
                `(("A" "Insertion" "new ") ("B" "Deletion" "") ("C" "Formatting" "styled")
                  ("E" "Paragraph break deleted" "") ("D" "Paragraph formatting" ,(string-append "two\ta" line-break-char "b" page-break-char object-char "7 link")) ("F" "Row inserted" ""))))


(test-case "headers, footers and notes are read-only stories; notes number in order of reference"
  (define body (string-append
                "<w:p><w:r><w:t>Second note first</w:t></w:r><w:r><w:footnoteReference w:id=\"7\"/></w:r>"
                "<w:r><w:t xml:space=\"preserve\"> then </w:t></w:r><w:r><w:footnoteReference w:id=\"3\"/></w:r>"
                "<w:r><w:endnoteReference w:id=\"2\"/></w:r></w:p>"
                "<w:tbl><w:tr><w:tc><w:tcPr><w:gridSpan w:val=\"2\"/><w:vMerge w:val=\"restart\"/></w:tcPr><w:p><w:r><w:t>wide</w:t></w:r></w:p></w:tc></w:tr>"
                "<w:tr><w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p/></w:tc></w:tr></w:tbl>"
                "<w:p/><w:sectPr><w:headerReference w:type=\"default\" r:id=\"rId20\"/><w:footerReference w:type=\"first\" r:id=\"rId21\"/></w:sectPr>"))
  (define header (string-append "<?xml version=\"1.0\"?><w:hdr " wml-namespaces "><w:p><w:r><w:t>Doe v. Roe</w:t></w:r>"
                                "<w:r><w:pict><v:shape><v:textbox><w:txbxContent><w:p><w:r><w:t>DRAFT</w:t></w:r></w:p></w:txbxContent></v:textbox></v:shape></w:pict></w:r></w:p></w:hdr>"))
  (define footer (string-append "<?xml version=\"1.0\"?><w:ftr " wml-namespaces "><w:p><w:r><w:t>Page </w:t></w:r>"
                                "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText> PAGE </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>"
                                "<w:r><w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p></w:ftr>"))
  (define (note kind id text [type #f])
    (format "<w:~a w:id=\"~a\"~a><w:p><w:r><w:~aRef/></w:r><w:r><w:t xml:space=\"preserve\"> ~a</w:t></w:r></w:p></w:~a>"
            kind id (if type (format " w:type=\"~a\"" type) "") kind text kind))
  (define footnotes (string-append "<?xml version=\"1.0\"?><w:footnotes " wml-namespaces ">" (note "footnote" "-1" "" "separator") (note "footnote" "0" "" "continuationSeparator")
                                   (note "footnote" "3" "Third id, second reference.") (note "footnote" "7" "Seventh id, first reference.") "</w:footnotes>"))
  (define endnotes (string-append "<?xml version=\"1.0\"?><w:endnotes " wml-namespaces ">" (note "endnote" "2" "An endnote.") "</w:endnotes>"))
  (define pk (make-package (doc-xml body) #:parts (list (cons "word/header1.xml" header) (cons "word/footnotes.xml" footnotes) (cons "word/endnotes.xml" endnotes))))
  ;; build.rkt names the header part's relationship rId14 and has no footer: point the sectPr at it.
  (define rels (bytes->string/utf-8 (package-ref pk "word/_rels/document.xml.rels")))
  (define rid (cadr (regexp-match #rx"Id=\"(rId[0-9]+)\" Type=\"[^\"]*/header\"" rels)))
  (define pk2 (package-set (package-set pk "word/document.xml" (string->bytes/utf-8 (doc-xml (regexp-replace "rId20" body rid))))
                           "word/footer1.xml" (string->bytes/utf-8 footer)))
  (define pk3 (package-set pk2 "word/_rels/document.xml.rels"
                           (string->bytes/utf-8 (regexp-replace "</Relationships>" rels "<Relationship Id=\"rId21\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer\" Target=\"footer1.xml\"/></Relationships>"))))
  (define pr (docx-projection (open-docx pk3)))
  (define stories (projection-stories pr))
  (check-equal? (map (lambda (s) (list (story-view-kind s) (story-view-type s) (story-view-read-only? s))) stories)
                '((header "default" #t) (footer "first" #t)))
  (check-equal? (para-view-text (car (story-view-blocks (car stories)))) (string-append "Doe v. Roe" object-char))
  (check-equal? (para-view-text (car (story-view-blocks (cadr stories)))) "Page 1" "the footer's PAGE field shows its last result")
  (check-true (string-prefix? (para-view-id (car (story-view-blocks (car stories)))) "word/header1.xml:") "story IDs never collide with the body's")
  (define notes (projection-notes pr))
  (check-equal? (map (lambda (n) (list (note-view-kind n) (note-view-id n) (note-view-label n))) notes)
                '((footnote "7" "1") (footnote "3" "2") (endnote "2" "i")) "numbered by first reference; separators skipped; endnotes in roman")
  (check-equal? (para-view-text (car (note-view-blocks (car notes)))) (string-append object-char " Seventh id, first reference."))
  (define cells (car (table-view-rows (findf table-view? (projection-blocks pr)))))
  (check-equal? (list (cell-view-grid-span (car cells)) (cell-view-v-merge (car cells))) '(2 restart))
  (check-equal? (cell-view-v-merge (car (cadr (table-view-rows (findf table-view? (projection-blocks pr)))))) 'continue)
  ;; The watermark in the header is in the content report.
  (local-require "../content.rkt")
  (define tb (findf (lambda (i) (eq? (content-item-what i) 'text-box)) (docx-content-report (open-docx pk3))))
  (check-equal? (and tb (cdr (car (content-item-examples tb)))) "DRAFT"))

(test-case "the corpus contract's footnote"
  (define pr (docx-projection (open-docx (path->string (build-path corpus-dir "pandoc-contract.docx")))))
  (define n (car (projection-notes pr)))
  (check-equal? (note-view-label n) "1")
  (check-regexp-match #rx"The Effective Date is the later of the two signature dates" (para-view-text (car (note-view-blocks n)))))

;; rd-view-edit: a document projected again through a cache after each edit is projected exactly as
;; without one, and the paragraphs an edit did not touch keep their views' text and spans (the view's
;; line diff compares them by identity), even when an inserted paragraph renumbers them.
(test-case "projecting through a cache after edits gives the same projection, reusing untouched paragraphs"
  (local-require "../ops.rkt")
  (for ([f (in-list (directory-list corpus-dir #:build? #t))] #:when (regexp-match? #rx"[.]docx$" (path->string f)))
    (define d (open-docx (path->string f)))
    (define cache (make-projection-cache))
    (define pr0 (docx-projection d #:cache cache))
    (check-equal? pr0 (docx-projection d) (format "the first projection through the cache, ~a" f))
    (define pvs0 (projection-paragraphs (projection-blocks pr0)))
    (define target (findf (lambda (pv) (> (string-length (para-view-text pv)) 3)) pvs0))
    (when target
      (define-values (st1 ch1) (insert-text (make-edit-state d) (cons (para-view-id target) 1) "Q"))
      (define-values (st2 ch2) (split-paragraph st1 (cons (para-view-id target) 2)))
      (define d2 (edit-state-docx st2))
      (define pr2 (docx-projection d2 #:cache cache))
      (check-equal? pr2 (docx-projection d2) (format "after an insert and a split, ~a" f))
      (define by-id (for/hash ([pv (in-list (projection-paragraphs (projection-blocks pr2)))]) (values (para-view-id pv) pv)))
      (for ([pv (in-list pvs0)] #:unless (equal? (para-view-id pv) (para-view-id target)))
        (define now (hash-ref by-id (para-view-id pv) #f))
        (when now
          (check-eq? (para-view-text now) (para-view-text pv) "an untouched paragraph keeps its text object")
          (check-eq? (para-view-spans now) (para-view-spans pv) "and its spans"))))))
