#lang racket/base
;; Compare's contract (docs/RICH-DOCUMENTS-DESIGN.md §1): accepting every change of the redline
;; reads as the revised document, rejecting every change as the original -- checked on hand-made
;; cases at every boundary (start, middle, end, around tables), on random document pairs, and on
;; random edits of the corpus documents, where pandoc's own accept and reject must agree too. The
;; redline must also survive our own writer and reader unchanged.
(require racket/list racket/port racket/runtime-path racket/string racket/system racket/file
         rackunit "../xml.rkt" "../package.rkt" "../model.rkt" "../revisions.rkt" "../normalize.rkt"
         "../compare.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define (doc body) (open-docx (make-package (doc-xml body))))
(define (r text [rpr ""]) (format "<w:r>~a<w:t xml:space=\"preserve\">~a</w:t></w:r>" (if (string=? rpr "") "" (format "<w:rPr>~a</w:rPr>" rpr)) text))
(define (p #:ppr [ppr ""] . inner) (string-append "<w:p>" (if (string=? ppr "") "" (format "<w:pPr>~a</w:pPr>" ppr)) (string-append* inner) "</w:p>"))
(define sect "<w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/></w:sectPr>")

(define (redline a b) (compare-docx a b #:author "Tester" #:date "2026-10-17T00:00:00Z"))
(define (check-redline a b [msg ""])
  (define red (redline a b))
  (define rb (docx-body red))
  (check-equal? (normalize-blocks (accept-all rb)) (normalize-blocks (accept-all (docx-body b))) (string-append "accept-all is the revised document " msg))
  (check-equal? (normalize-blocks (reject-all rb)) (normalize-blocks (accept-all (docx-body a))) (string-append "reject-all is the original " msg))
  ;; Through bytes and back: the writer and reader agree on what compare made.
  (define again (open-docx (docx->bytes red #:force? #t)))
  (check-equal? (normalize-blocks (docx-body again)) (normalize-blocks rb) (string-append "the redline survives saving " msg))
  red)

(define (texts red view) (blocks-text (docx-body red) #:view view))

(test-case "a changed word"
  (define red (check-redline (doc (string-append (p (r "The fee is fifty dollars.")) sect))
                             (doc (string-append (p (r "The fee is sixty dollars.")) sect))))
  (check-equal? (map revision-kind (list-revisions (docx-body red))) '(del ins))
  (check-equal? (map revision-text (list-revisions (docx-body red))) '("fifty" "sixty"))
  (check-equal? (remove-duplicates (map revision-author (list-revisions (docx-body red)))) '("Tester")))

(test-case "identical documents make no revisions"
  (define d (doc (string-append (p (r "One.")) (p (r "Two" "<w:b/>") (r " three")) sect)))
  (check-equal? (list-revisions (docx-body (check-redline d d))) '()))

(test-case "paragraphs inserted and deleted at the start, middle and end"
  (define base (list "Alpha one." "Bravo two." "Charlie three." "Delta four."))
  (define (mk ps) (doc (string-append (string-append* (map (lambda (s) (p (r s))) ps)) sect)))
  (for ([b (list (cons "New first." base) (append base (list "New last."))
                 (list "Alpha one." "Inserted." "Bravo two." "Charlie three." "Delta four.")
                 (cdr base) (drop-right base 1) (list "Alpha one." "Delta four.")
                 (list "Completely different text here.") (list "Delta four." "Alpha one."))]
        [i (in-naturals)])
    (check-redline (mk base) (mk b) (format "(case ~a)" i))))

(test-case "the last paragraph changes, with different paragraph properties"
  (define a (doc (string-append (p #:ppr "<w:jc w:val=\"left\"/>" (r "Keep this.")) (p #:ppr "<w:jc w:val=\"center\"/>" (r "Old ending.")) sect)))
  (define b (doc (string-append (p #:ppr "<w:jc w:val=\"left\"/>" (r "Keep this.")) (p #:ppr "<w:jc w:val=\"right\"/>" (r "Brand new closing words.")) sect)))
  (check-redline a b))

(test-case "formatting only: w:rPrChange; paragraph properties only: w:pPrChange"
  (define a (doc (string-append (p #:ppr "<w:jc w:val=\"left\"/>" (r "Plain words here.")) sect)))
  (define b (doc (string-append (p #:ppr "<w:jc w:val=\"both\"/>" (r "Plain ") (r "words" "<w:b/>") (r " here.")) sect)))
  (define red (check-redline a b))
  (check-equal? (sort (map revision-kind (list-revisions (docx-body red))) symbol<?) '(pPrChange rPrChange)))

(test-case "tables: a cell edited, a row added, a row removed, a table added"
  (define (tbl rows) (string-append "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid>"
                                    (string-append* (for/list ([row rows]) (format "<w:tr><w:tc>~a</w:tc><w:tc>~a</w:tc></w:tr>" (p (r (car row))) (p (r (cadr row))))))
                                    "</w:tbl>"))
  (define a (doc (string-append (p (r "Before.")) (tbl '(("Name" "Role") ("Acme" "Buyer") ("Beta" "Seller"))) (p (r "After.")) sect)))
  (define b (doc (string-append (p (r "Before.")) (tbl '(("Name" "Role") ("Acme" "Purchaser") ("Gamma" "Agent"))) (p (r "After.")) sect)))
  (define red (check-redline a b))
  (check-true (pair? (filter (lambda (rv) (memq (revision-kind rv) '(row-ins row-del))) (list-revisions (docx-body red)))))
  (check-redline (doc (string-append (p (r "Text.")) sect)) (doc (string-append (p (r "Text.")) (tbl '(("A" "B"))) (p (r "More.")) sect)) "(table added)")
  (check-redline (doc (string-append (p (r "Text.")) (tbl '(("A" "B"))) (p (r "More.")) sect)) (doc (string-append (p (r "Text.")) (p (r "More.")) sect)) "(table removed)"))

(test-case "the original's references to its own parts are not carried over"
  (define a (doc (string-append (p (r "Keep ") "<w:commentRangeStart w:id=\"0\"/>" (r "gone words")
                                   "<w:commentRangeEnd w:id=\"0\"/><w:r><w:commentReference w:id=\"0\"/></w:r>"
                                   "<w:bookmarkStart w:id=\"5\" w:name=\"x\"/><w:r><w:footnoteReference w:id=\"2\"/></w:r><w:bookmarkEnd w:id=\"5\"/>"
                                   "<w:hyperlink r:id=\"rId9\">" (r " linked") "</w:hyperlink>")
                                sect)))
  (define b (doc (string-append (p (r "Keep")) sect)))
  (define out (x->string (car (blocks->x (docx-body (redline a b))))))
  (for ([bad (list "commentRangeStart" "commentReference" "bookmarkStart" "footnoteReference" "hyperlink" "rId9")])
    (check-false (string-contains? out bad) bad))
  (check-regexp-match #rx"<w:delText[^>]*>[^<]*gone" out))

(test-case "the revised document's own markers, hyperlinks and fields are kept"
  (define a (doc (string-append (p (r "See section one.")) sect)))
  (define b (doc (string-append (p (r "See ") "<w:hyperlink r:id=\"rId3\">" (r "section") "</w:hyperlink>"
                                   "<w:bookmarkStart w:id=\"1\" w:name=\"b\"/>" (r " two")
                                   "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText> PAGE </w:instrText></w:r>"
                                   "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>" (r "3") "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r>"
                                   "<w:bookmarkEnd w:id=\"1\"/>" (r "."))
                                sect)))
  (define red (check-redline a b))
  (define out (x->string (car (blocks->x (docx-body red)))))
  (for ([good (list "rId3" "bookmarkStart" "PAGE" "fldCharType=\"separate\"")]) (check-true (string-contains? out good) good))
  (check-equal? (texts red 'accepted) "See section two3.\n"))

(test-case "revision ids start above the revised document's own ids and are unique"
  (define a (doc (string-append (p (r "a b c d")) sect)))
  (define b (doc (string-append (p "<w:bookmarkStart w:id=\"40\" w:name=\"m\"/>" (r "a x c y") "<w:bookmarkEnd w:id=\"40\"/>") sect)))
  (define ids (regexp-match* #px"w:(?:ins|del) w:id=\"([0-9]+)\"" (x->string (car (blocks->x (docx-body (redline a b))))) #:match-select cadr))
  (check-true (pair? ids))
  (check-true (andmap (lambda (s) (> (string->number s) 40)) ids))
  (check-equal? (length ids) (length (remove-duplicates ids))))

;; ---- random pairs ------------------------------------------------------------------------------

(define words '("the" "Party" "shall" "pay" "fee" "within" "thirty" "days" "notice" "of" "Agreement" "Company"
                "terminate" "breach" "cure" "Section" "1.01" "(a)" "Affiliate" "means," "and" "or" "not"))
(define (rand-words n) (string-join (for/list ([i (in-range n)]) (list-ref words (random (length words)))) " "))
(define rprs '("" "<w:b/>" "<w:i/>" "<w:u w:val=\"single\"/>" "<w:strike/>"))
(define pprs '("" "<w:jc w:val=\"both\"/>" "<w:jc w:val=\"center\"/>" "<w:ind w:left=\"720\"/>" "<w:pStyle w:val=\"Heading1\"/>"))
(define (rand-para)
  (apply p #:ppr (list-ref pprs (random (length pprs)))
         (for/list ([i (in-range (add1 (random 3)))]) (r (string-append (rand-words (add1 (random 6))) " ") (list-ref rprs (random (length rprs)))))))
(define (rand-row) (list (rand-words 2) (rand-words 2)))
(define (rand-table) (cons 'tbl (for/list ([i (in-range (add1 (random 3)))]) (rand-row))))
(define (render b)
  (if (string? b)
      b
      (string-append "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid>"
                     (string-append* (for/list ([row (in-list (cdr b))])
                                       (format "<w:tr><w:tc>~a</w:tc><w:tc>~a</w:tc></w:tr>" (p (r (car row))) (p (r (cadr row))))))
                     "</w:tbl>")))
(define (rand-blocks)
  (define n (add1 (random 7)))
  (append (for/list ([i (in-range n)]) (if (zero? (random 5)) (rand-table) (rand-para)))
          (list (rand-para))))                    ; a body ends with a paragraph, as Word's do
(define (mutate-table t)
  (define rows (cdr t))
  (define k (random (length rows)))
  (cons 'tbl
        (case (random 3)
          [(0) (for/list ([row (in-list rows)] [i (in-naturals)]) (if (= i k) (list (car row) (rand-words 2)) row))]
          [(1) (append (take rows k) (list (rand-row)) (drop rows k))]
          [else (if (> (length rows) 1) (append (take rows k) (drop rows (add1 k))) rows)])))
(define (mutate bs)
  (for/fold ([bs bs]) ([k (in-range (add1 (random 3)))])
    (define n (length bs))
    (define i (random (max 1 n)))
    (case (random 7)
      [(0) (if (> n 1) (append (take bs i) (drop bs (add1 i))) bs)]
      [(1) (append (take bs i) (list (rand-para)) (drop bs i))]
      [(2) (append (take bs i) (list (rand-para)) (drop bs (min n (add1 i))))]
      [(3) (if (> n 1) (let ([x (list-ref bs i)] [rest (append (take bs i) (drop bs (add1 i)))]) (let ([j (random (length rest))]) (append (take rest j) (list x) (drop rest j)))) bs)]
      [(4) (append bs (list (rand-para)))]
      [(5) (for/list ([b (in-list bs)]) (if (pair? b) (mutate-table b) b))]
      [else (append (list (rand-para)) bs)])))
(define (ends-with-para bs) (if (string? (last bs)) bs (append bs (list (p (r "End."))))))

(test-case "random pairs: accept-all is the revised document, reject-all the original"
  (random-seed 42)
  (for ([trial (in-range 500)])
    (define as (rand-blocks))
    (define bs (ends-with-para (mutate as)))
    (check-redline (doc (string-append (string-append* (map render as)) sect)) (doc (string-append (string-append* (map render bs)) sect))
                   (format "(trial ~a)" trial))))

;; ---- the corpus, edited, with pandoc as the second opinion -----------------------------------

(define pandoc (find-executable-path "pandoc"))
(define (pandoc-words bs mode)
  (define tmp (make-temporary-file "rackmac-cmp-~a.docx"))
  (call-with-output-file tmp #:exists 'truncate (lambda (o) (write-bytes bs o)))
  (define out (with-output-to-string (lambda () (system* pandoc "-f" "docx" "-t" "plain" "--wrap=none"
                                                         (format "--track-changes=~a" mode) (path->string tmp)))))
  (delete-file tmp)
  (append* (for/list ([line (in-list (string-split out "\n"))])
             (string-split (regexp-replace #px"^\\s*(?:[0-9]+[.)]|[-*])\\s+" line "")))))

;; Edits on the model: drop a paragraph, duplicate one with a word changed, reorder two.
(define (edit-body bs)
  (define ps (for/list ([b (in-list bs)] [i (in-naturals)] #:when (para? b)) i))
  (define (change-words pa)
    (struct-copy para pa [kids (for/list ([k (in-list (para-kids pa))])
                                 (if (run? k)
                                     (struct-copy run k [items (for/list ([it (in-list (run-items k))])
                                                                 (if (and (x? it) (eq? (x-name it) 'w:t))
                                                                     (x 'w:t '((xml:space . "preserve")) (list (string-replace (x-text it) "the" "THE")))
                                                                     it))])
                                     k))]))
  (cond
    [(< (length ps) 3) bs]
    [else
     (define i (list-ref ps 1))
     (define j (list-ref ps (sub1 (length ps))))
     (for/list ([b (in-list bs)] [k (in-naturals)] #:unless (= k i))
       (if (= k j) (change-words b) b))]))

(test-case "corpus documents with edits: our property, and pandoc's own accept and reject"
  (for ([f (in-list (directory-list corpus-dir #:build? #t))] #:when (regexp-match? #rx"[.]docx$" (path->string f)))
    (define a (open-docx (path->string f)))
    (define b (docx-with-body a (edit-body (accept-all (docx-body a)))))
    (define red (check-redline a b (path->string f)))
    (when pandoc
      (define red-bytes (docx->bytes red #:force? #t))
      (check-equal? (pandoc-words red-bytes "accept") (pandoc-words (docx->bytes b #:force? #t) "accept") (format "pandoc accept ~a" f))
      (check-equal? (pandoc-words red-bytes "reject") (pandoc-words (docx->bytes a #:force? #t) "accept") (format "pandoc reject ~a" f)))))
