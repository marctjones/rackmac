#lang racket/base
;; Fields: what is found, what is checked, and that only the unambiguous are updated.
(require racket/list racket/runtime-path racket/string rackunit
         "../model.rkt" "../revisions.rkt" "../fields.rkt" "../references.rkt" "../text.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define numbering
  (string-append "<?xml version=\"1.0\"?><w:numbering " wml-namespaces "><w:abstractNum w:abstractNumId=\"0\">"
                 "<w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"upperRoman\"/><w:lvlText w:val=\"Article %1\"/></w:lvl>"
                 "<w:lvl w:ilvl=\"1\"><w:start w:val=\"1\"/><w:numFmt w:val=\"decimalZero\"/><w:isLgl/><w:lvlText w:val=\"Section %1.%2\"/></w:lvl>"
                 "</w:abstractNum><w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))
(define (r t) (format "<w:r><w:t xml:space=\"preserve\">~a</w:t></w:r>" t))
(define (fc type) (format "<w:r><w:fldChar w:fldCharType=\"~a\"/></w:r>" type))
(define (fld instr result) (string-append (fc "begin") (format "<w:r><w:instrText xml:space=\"preserve\"> ~a </w:instrText></w:r>" instr)
                                          (fc "separate") (r result) (fc "end")))
(define (np level text [bookmark #f])
  (format "<w:p><w:pPr><w:numPr><w:ilvl w:val=\"~a\"/><w:numId w:val=\"1\"/></w:numPr></w:pPr>~a~a~a</w:p>" level
          (if bookmark (format "<w:bookmarkStart w:id=\"~a\" w:name=\"~a\"/>" (string-length bookmark) bookmark) "") (r text)
          (if bookmark (format "<w:bookmarkEnd w:id=\"~a\"/>" (string-length bookmark)) "")))
(define body
  (string-append
   (np 0 "Definitions")
   (np 1 "Terms" "_Ref1")
   (format "<w:p><w:pPr><w:numPr><w:ilvl w:val=\"1\"/><w:numId w:val=\"1\"/></w:numPr></w:pPr><w:bookmarkStart w:id=\"2\" w:name=\"_Ref2\"/>~a<w:bookmarkEnd w:id=\"2\"/>~a<w:bookmarkStart w:id=\"3\" w:name=\"EffDate\"/>~a<w:bookmarkEnd w:id=\"3\"/></w:p>"
           (r "Payment") (r " due on ") (r "the Effective Date"))
   "<w:p>" (r "See ") (fld "REF _Ref2 \\r \\h" "Section 1.01") (r ", ") (fld "REF _Ref2 \\r" "1.01") (r ", ")
   (fld "REF _Ref1 \\r \\h" "Section 1.01") (r ", ") (fld "REF EffDate \\h" "the Old Date") (r ", ")
   (fld "REF _Gone \\h" "Error! Reference source not found.") (r ", ") (fld "PAGEREF _Ref1 \\h" "4") (r ", ")
   (fld "REF _Ref1 \\n" "a)") "</w:p>"
   "<w:p>" (fld "SEQ Table \\* ARABIC" "3") (r " ") (fld "SEQ Table \\* ARABIC" "2") (r " ")
   "<w:fldSimple w:instr=\" REF _Ref2 \\r \">" (r "Section 1.05") "</w:fldSimple></w:p>"
   "<w:p>" (fc "begin") "<w:r><w:instrText> TOC \\o \"1-3\" </w:instrText></w:r>" (fc "separate") (r "Definitions 1") "</w:p>"
   "<w:p>" (r "Terms 2") (fc "end") "</w:p>"
   "<w:p>" (fc "begin") "<w:r><w:instrText> REF _Ref2 \\r </w:instrText></w:r>" (fc "separate")
   "<w:ins w:id=\"9\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\">" (r "Section 1.09") "</w:ins>" (fc "end") "</w:p>"))
(define d (open-docx (make-package (doc-xml body) #:parts (list (cons "word/numbering.xml" numbering)))))
(define fs (docx-fields d))

(test-case "every field is found, with its status"
  (check-equal? (for/list ([f fs]) (list (field-type f) (field-target f) (field-result f) (field-status f) (field-expected f)))
                '(("REF" "_Ref2" "Section 1.01" stale "Section 1.02")
                  ("REF" "_Ref2" "1.01" stale "1.02")
                  ("REF" "_Ref1" "Section 1.01" current "Section 1.01")
                  ("REF" "EffDate" "the Old Date" stale "the Effective Date")
                  ("REF" "_Gone" "Error! Reference source not found." missing-target #f)
                  ("PAGEREF" "_Ref1" "4" page-dependent #f)
                  ("REF" "_Ref1" "a)" not-checked #f)
                  ("SEQ" "Table" "3" stale "1")
                  ("SEQ" "Table" "2" current "2")
                  ("REF" "_Ref2" "Section 1.05" stale "Section 1.02")
                  ("TOC" #f #f word-updates #f)
                  ("REF" "_Ref2" "Section 1.09" stale "Section 1.02"))))

(test-case "only the unambiguous are updated, each into the form it had"
  (check-equal? (map field-updatable? fs) '(#t #t #f #t #f #f #f #t #f #t #f #f))
  (define-values (d2 updated left) (update-fields d))
  (check-equal? (length updated) 5)
  (check-equal? (map field-result left) '("Section 1.09") "a stale field with a tracked change in its result is listed, not touched")
  (define t (document-text d2))
  (check-true (string-contains? t "See Section 1.02, 1.02, Section 1.01, the Effective Date, Error!"))
  (check-true (string-contains? t "1 2 Section 1.02"))
  (check-true (string-contains? t "Section 1.09") "the untouched one stays")
  (check-true (string-contains? t "Terms 2") "the TOC is Word's to rebuild")
  (check-equal? (map field-result (filter (lambda (f) (eq? (field-status f) 'stale)) (docx-fields d2))) '("Section 1.09")
                "after the update only the one left alone is stale"))

(test-case "updating in track mode makes the change reviewable"
  (define-values (d3 updated left) (update-fields d #:track (cons "Rackmac" "2026-10-17T00:00:00Z")))
  (check-true (string-contains? (blocks-text (accept-all (docx-body d3))) "See Section 1.02, 1.02"))
  (check-true (string-contains? (blocks-text (reject-all (docx-body d3))) "See Section 1.01, 1.01")))

(test-case "the corpus: fields found without error"
  (for ([f (in-list (directory-list corpus-dir #:build? #t))] #:when (regexp-match? #rx"[.]docx$" (path->string f)))
    (check-true (list? (docx-fields (open-docx (path->string f)))))))

(test-case "the report lists stale and broken cross-references for the banner, and page fields as Word's"
  (local-require "../report.rkt" "../content.rkt")
  (define items (docx-report d))
  (define (it what) (findf (lambda (i) (eq? (content-item-what i) what)) items))
  (check-equal? (content-item-count (it 'stale-field)) 6 "five updatable, and the one with a tracked change in it")
  (check-equal? (content-item-count (it 'missing-target)) 1)
  (check-equal? (content-item-status (it 'page-field)) 'read-only)
  (check-equal? (content-item-status (it 'word-field)) 'read-only)
  (check-not-false (memq (it 'stale-field) (report-warnings items)))
  (check-false (memq (it 'page-field) (report-warnings items))))

(test-case "a number with those of the levels above it, and without its last full stop"
  (define plain
    (string-append "<?xml version=\"1.0\"?><w:numbering " wml-namespaces "><w:abstractNum w:abstractNumId=\"0\">"
                   "<w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"decimal\"/><w:lvlText w:val=\"%1.\"/></w:lvl>"
                   "<w:lvl w:ilvl=\"1\"><w:start w:val=\"1\"/><w:numFmt w:val=\"lowerLetter\"/><w:lvlText w:val=\"%2.\"/></w:lvl>"
                   "<w:lvl w:ilvl=\"2\"><w:start w:val=\"1\"/><w:numFmt w:val=\"lowerRoman\"/><w:lvlText w:val=\"(%3)\"/></w:lvl>"
                   "</w:abstractNum><w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))
  (define d (open-docx (make-package (doc-xml (string-append (np 0 "One") (np 0 "Two") (np 1 "A") (np 2 "I") (np 2 "II" "_Ref7")
                                                             "<w:p>" (fld "REF _Ref7 \\w \\h" "1.a(iv)") (r " ") (fld "REF _Ref7 \\w" "somewhere") "</w:p>"))
                                     #:parts (list (cons "word/numbering.xml" plain)))))
  (check-equal? (sort (hash-values (paragraph-references d)) string<?) '("1" "2" "2.a" "2.a(i)" "2.a(ii)"))
  (check-equal? (for/list ([f (docx-fields d)]) (list (field-status f) (field-expected f))) '((stale "2.a(ii)") (not-checked #f))))

(test-case "what a field asks for and Rackmac does not see through is not taken for out of date"
  (define (statuses body . parts) (map field-status (docx-fields (open-docx (make-package (doc-xml body) #:parts parts)))))
  (define (marked name . inside) (string-append "<w:bookmarkStart w:id=\"7\" w:name=\"" name "\"/>" (apply string-append inside) "<w:bookmarkEnd w:id=\"7\"/>"))
  (define (after . fields) (string-append "<w:p>" (marked "Buyer" (r "the buyer")) "</w:p><w:p>" (apply string-append fields) "</w:p>"))
  (check-equal? (statuses (after (fld "REF Buyer \\* Upper" "THE BUYER") (fld "REF Buyer \\* FirstCap" "The buyer") (fld "REF Buyer \\* Caps \\h" "The Buyer") (fld "REF Buyer \\* MERGEFORMAT" "the buyer")
                                 (fld "REF \"Buyer\"" "the buyer") (fld "REF buyer" "the buyer")))
                '(current current current current current current))
  (check-equal? (statuses (after (fld "REF Buyer \\* Upper" "THE SELLER") (fld "REF Seller" "the seller"))) '(stale missing-target))
  ;; round a picture, in a content control, in a note, given by another field
  (check-equal? (statuses (string-append "<w:p>" (marked "Logo") "</w:p><w:sdt><w:sdtContent><w:p>" (marked "Held" (r "x")) "</w:p></w:sdtContent></w:sdt><w:p>"
                                         (fld "SET Price 12" "12") (fld "REF Logo" "ACME") (fld "REF Held" "y") (fld "REF Price" "12") (fld "REF Noted" "z") "</w:p>")
                          (cons "word/footnotes.xml" (string-append "<?xml version=\"1.0\"?><w:footnotes " wml-namespaces "><w:footnote w:id=\"2\"><w:p>" (marked "Noted" (r "n")) "</w:p></w:footnote></w:footnotes>")))
                '(not-checked not-checked not-checked not-checked not-checked)))

(test-case "where the references are that are out of date"
  (define d (open-docx (make-package (doc-xml (string-append "<w:p><w:bookmarkStart w:id=\"7\" w:name=\"_Ref1\"/>" (r "Payment") "<w:bookmarkEnd w:id=\"7\"/></w:p>"
                                                             "<w:p>" (r "See ") (fld "REF _Ref1 \\h" "Payment") (r ", ") (fld "REF _Ref1 \\h" "Price") (r " and ") "<w:fldSimple w:instr=\"REF _Ref2\">" (r "Costs") "</w:fldSimple></w:p>"
                                                             "<w:tbl><w:tr><w:tc><w:p>" (fld "REF _Ref1" "Pay") "</w:p></w:tc></w:tr></w:tbl><w:p/>")))))
  (define text (word-text-string (docx->text d)))
  (check-equal? (for/list ([o (in-list (old-references d))]) (cons (substring text (first o) (second o)) (third o))) '(("Price" . "Payment") ("Costs" . #f) ("Pay" . "Payment"))))
