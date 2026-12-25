#lang racket/base
;; Accept and reject (docs/RICH-DOCUMENTS-DESIGN.md §3.3 rule 8): one test per rule of
;; revisions.rkt's header, then the corpus's redline against pandoc's own accept and reject.
(require racket/list racket/port racket/runtime-path racket/string racket/system racket/file
         rackunit "../xml.rkt" "../package.rkt" "../model.rkt" "../revisions.rkt" "../normalize.rkt"
         "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define (body s) (docx-body (open-docx (make-package (doc-xml s)))))
(define (txt bs) (blocks-text bs))
(define (r text [rpr ""]) (format "<w:r>~a<w:t xml:space=\"preserve\">~a</w:t></w:r>" rpr text))
(define (dr text) (format "<w:r><w:delText xml:space=\"preserve\">~a</w:delText></w:r>" text))
(define (ins inner [who "A"]) (format "<w:ins w:id=\"1\" w:author=\"~a\" w:date=\"2026-10-01T00:00:00Z\">~a</w:ins>" who inner))
(define (del inner [who "A"]) (format "<w:del w:id=\"1\" w:author=\"~a\" w:date=\"2026-10-01T00:00:00Z\">~a</w:del>" who inner))
(define (mark kind [who "A"]) (format "<w:rPr><w:~a w:id=\"5\" w:author=\"~a\" w:date=\"2026-10-01T00:00:00Z\"/></w:rPr>" kind who))
(define (p #:ppr [ppr ""] . inner) (string-append "<w:p>" (if (string=? ppr "") "" (string-append "<w:pPr>" ppr "</w:pPr>")) (string-append* inner) "</w:p>"))

(test-case "insertions and deletions"
  (define b (body (p (r "a ") (ins (r "new ")) (del (dr "old ")) (r "z"))))
  (check-equal? (txt (accept-all b)) "a new z\n")
  (check-equal? (txt (reject-all b)) "a old z\n")
  (check-equal? (list-revisions (accept-all b)) '())
  (check-equal? (list-revisions (reject-all b)) '())
  (define rejected (car (reject-all b)))
  (check-true (for/or ([i (in-list (para-kids rejected))])
                (and (run? i) (ormap (lambda (it) (and (x? it) (eq? (x-name it) 'w:t) (equal? (x-text it) "old "))) (run-items i))))
              "a rejected deletion's w:delText becomes w:t"))

(test-case "a deletion nested in someone else's insertion"
  (define b (body (p (r "a ") (ins (string-append (r "b ") (del (dr "c ") "B")) "A") (r "d"))))
  (check-equal? (txt (accept-all b)) "a b d\n")
  (check-equal? (txt (reject-all b)) "a d\n")
  (check-equal? (txt (accept-by-author b "B")) "a b d\n" "B's deletion accepted: c is gone, A's insertion remains")
  (check-equal? (map revision-author (list-revisions (accept-by-author b "B"))) '("A"))
  (define restored (reject-by-author b "B"))
  (check-equal? (blocks-text restored #:view 'all) "a b c d\n" "B's deletion rejected: c is back inside A's insertion")
  (check-equal? (map revision-author (list-revisions restored)) '("A")))

(test-case "formatting changes: w:rPrChange"
  (define b (body (p "<w:r><w:rPr><w:b/><w:rPrChange w:id=\"2\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"><w:rPr><w:i/></w:rPr></w:rPrChange></w:rPr><w:t>x</w:t></w:r>")))
  (check-equal? (normalize-blocks (accept-all b)) '((p () ((((w:b ())) . "x")))))
  (check-equal? (normalize-blocks (reject-all b)) '((p () ((((w:i ())) . "x"))))))

(test-case "paragraph formatting changes keep the mark's run properties and section"
  (define b (body (p #:ppr (string-append "<w:jc w:val=\"both\"/><w:rPr><w:b/></w:rPr><w:sectPr/>"
                                          "<w:pPrChange w:id=\"3\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"><w:pPr><w:jc w:val=\"left\"/></w:pPr></w:pPrChange>")
                     (r "x"))))
  (define accepted (para-ppr (car (accept-all b))))
  (define rejected (para-ppr (car (reject-all b))))
  (check-equal? (map x-name (x-elements accepted)) '(w:jc w:rPr w:sectPr))
  (check-equal? (x-attr (x-kid accepted 'w:jc) 'w:val) "both")
  (check-equal? (map x-name (x-elements rejected)) '(w:jc w:rPr w:sectPr))
  (check-equal? (x-attr (x-kid rejected 'w:jc) 'w:val) "left"))

(test-case "a deleted paragraph mark joins the next paragraph, which keeps its properties"
  (define b (body (string-append (p #:ppr (string-append "<w:jc w:val=\"left\"/>" (mark "del")) (r "one "))
                                 (p #:ppr "<w:jc w:val=\"right\"/>" (r "two")))))
  (define a (accept-all b))
  (check-equal? (txt a) "one two\n")
  (check-equal? (length a) 1)
  (check-equal? (x-attr (x-kid (para-ppr (car a)) 'w:jc) 'w:val) "right")
  (define rj (reject-all b))
  (check-equal? (txt rj) "one \ntwo\n")
  (check-false (para-mark-revision (car rj)) "the rejected mark revision is cleared"))

(test-case "an inserted paragraph mark: reject joins, accept keeps"
  (define b (body (string-append (p #:ppr (mark "ins") (r "one ")) (p (r "two")))))
  (check-equal? (txt (accept-all b)) "one \ntwo\n")
  (check-equal? (txt (reject-all b)) "one two\n"))

(test-case "joins chain, pass over bookmarks, and stop at a table or the end"
  (define b (body (string-append (p #:ppr (mark "del") (r "a")) (p #:ppr (mark "del") (r "b"))
                                 "<w:bookmarkStart w:id=\"7\" w:name=\"x\"/>" (p (r "c")))))
  (check-equal? (txt (accept-all b)) "abc\n")
  (define t (body (string-append (p #:ppr (mark "del") (r "a"))
                                 "<w:tbl><w:tr><w:tc>" (p (r "cell")) "</w:tc></w:tr></w:tbl>"
                                 (p #:ppr (mark "del") (r "last")))))
  (define at (accept-all t))
  (check-equal? (txt at) "a\ncell\nlast\n")
  (check-equal? (map (lambda (b) (if (para? b) (para-mark-revision b) 'table)) at) '(#f table #f)))

(test-case "row insertions and deletions"
  (define (tr mark text) (format "<w:tr>~a<w:tc>~a</w:tc></w:tr>"
                                 (if mark (format "<w:trPr><w:~a w:id=\"9\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"/></w:trPr>" mark) "")
                                 (p (r text))))
  (define b (body (string-append "<w:tbl>" (tr #f "keep") (tr "ins" "added") (tr "del" "removed") "</w:tbl>" (p (r "end")))))
  (check-equal? (txt (accept-all b)) "keep\nadded\nend\n")
  (check-equal? (txt (reject-all b)) "keep\nremoved\nend\n")
  (check-equal? (list-revisions (accept-all b)) '()))

(test-case "moves: accepting leaves the text at its destination, rejecting at its origin; range markers go"
  (define (mv kind text) (format "<w:~aRangeStart w:id=\"10\" w:name=\"move1\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"/>~a<w:~aRangeEnd w:id=\"10\"/>"
                                 kind
                                 (format "<w:~a w:id=\"11\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\">~a</w:~a>" kind
                                         (if (equal? kind "moveFrom") (format "<w:r><w:delText>~a</w:delText></w:r>" text) (r text)) kind)
                                 kind))
  (define b (body (string-append (p (r "First. ") (mv "moveFrom" "Moved clause.")) (p (r "Second. ") (mv "moveTo" "Moved clause.")))))
  (check-equal? (txt (accept-all b)) "First. \nSecond. Moved clause.\n")
  (check-equal? (txt (reject-all b)) "First. Moved clause.\nSecond. \n")
  (for ([out (list (accept-all b) (reject-all b))])
    (check-false (regexp-match? #rx"move(From|To)Range" (x->string (car (blocks->x out)))) "no range markers left")
    (check-equal? (list-revisions out) '()))
  (check-equal? (txt (accept-by-author b "A")) "First. \nSecond. Moved clause.\n" "by author too")
  ;; A moved paragraph mark resolves like a deleted or inserted one.
  (define m (body (string-append (p #:ppr (mark "moveFrom") (r "joined ")) (p (r "next")))))
  (check-equal? (txt (accept-all m)) "joined next\n"))

(test-case "a decision that leaves moves alone skips and counts them"
  (define b (body (p "<w:moveFrom w:id=\"1\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\">" (dr "moved") "</w:moveFrom>"
                     (ins (r " kept")))))
  (define-values (out skipped) (resolve-revisions b (lambda (kind attrs) (if (memq kind '(moveFrom moveTo)) #f 'accept))))
  (check-equal? skipped 1)
  (check-equal? (map revision-kind (list-revisions out)) '(moveFrom)))

;; ---- the corpus redline against pandoc --------------------------------------------------------

(define pandoc (find-executable-path "pandoc"))
;; Pandoc's plain text, without the list markers it prints (numbering is not text in the model).
(define (pandoc-words file mode)
  (define out (with-output-to-string
                (lambda () (system* pandoc "-f" "docx" "-t" "plain" "--wrap=none" (format "--track-changes=~a" mode) file))))
  (append* (for/list ([line (in-list (string-split out "\n"))])
             (string-split (regexp-replace #px"^\\s*(?:[0-9]+[.)]|[-*])\\s+" line "")))))
(define (words s) (string-split s))

(test-case "the pandoc-made redline: authors, and the same text as pandoc's own accept and reject"
  (define f (path->string (build-path corpus-dir "pandoc-redline.docx")))
  (define d (open-docx f))
  (check-equal? (remove-duplicates (filter values (map revision-author (list-revisions (docx-body d)))))
                '("J. Roe" "A. Doe"))
  (define-values (accepted parts n) (resolve-docx d (lambda (k a) 'accept)))
  (check-equal? (list-revisions (docx-body accepted)) '())
  (when pandoc
    (check-equal? (words (document-text accepted)) (pandoc-words f "accept"))
    (check-equal? (words (blocks-text (reject-all (docx-body d)))) (pandoc-words f "reject"))
    ;; And the accepted document, written and read back by pandoc, says the same.
    (define tmp (make-temporary-file "rackmac-accepted-~a.docx"))
    (call-with-output-file tmp #:exists 'truncate
      (lambda (o) (write-bytes (package->bytes (docx->package accepted #:parts parts)) o)))
    (check-equal? (pandoc-words (path->string tmp) "accept") (pandoc-words f "accept"))
    (delete-file tmp)))

(test-case "a column that is inserted or deleted in every row is accepted and rejected, and a single cell is left"
  (define (cell words mark) (format "<w:tc><w:tcPr><w:tcW w:w=\"1\"/>~a</w:tcPr><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:tc>" (if mark (format "<w:~a w:id=\"1\" w:author=\"A\"/>" mark) "") words))
  (define (table . rows) (open-docx (make-package (doc-xml (string-append "<w:tbl><w:tblGrid><w:gridCol/><w:gridCol/><w:gridCol/></w:tblGrid>" (apply string-append (for/list ([r rows]) (string-append "<w:tr>" (apply string-append r) "</w:tr>"))) "</w:tbl><w:p/>")))))
  (define (words bs) (regexp-replace* #rx"[^a-z0-9]+" (blocks-text bs) " "))
  (define whole (docx-body (table (list (cell "a1" "cellDel") (cell "b1" #f) (cell "c1" "cellIns")) (list (cell "a2" "cellDel") (cell "b2" #f) (cell "c2" "cellIns")))))
  (check-equal? (words (accept-all whole)) "b1 c1 b2 c2 ")
  (check-equal? (words (reject-all whole)) "a1 b1 a2 b2 ")
  (check-false (regexp-match? #rx"cell(Ins|Del)" (format "~s" (list (accept-all whole) (reject-all whole)))))
  (define single (docx-body (table (list (cell "a1" "cellDel") (cell "b1" #f)) (list (cell "a2" #f) (cell "b2" #f)))))
  (check-equal? (accept-all single) single))
