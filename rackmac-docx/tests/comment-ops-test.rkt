#lang racket/base
;; Reply, resolve, reopen, edit and delete of comments (rd-comments-edit, #499): each written, saved,
;; reread, and undone to the original package; replies keep their parent; deleting removes the markers.
(require (for-syntax racket/base) racket/list racket/string rackunit
         "../xml.rkt" "../package.rkt" "../model.rkt" "../comments.rkt"
         "../ops.rkt" "../comment-ops.rkt" "../track.rkt" "build.rkt")

(define (doc body #:parts [parts '()]) (open-docx (docx-bytes body #:parts parts)))
(define (st-of body #:parts [parts '()]) (make-edit-state (doc body #:parts parts)))
(define (r text) (format "<w:r><w:t xml:space=\"preserve\">~a</w:t></w:r>" text))
(define (p id . inner) (format "<w:p w14:paraId=\"~a\">~a</w:p>" id (string-append* inner)))
(define-syntax-rule (op1 f st arg ...) (let-values ([(s c) (f st arg ...)]) s))
(define (reload st) (open-docx (edit-state->bytes st)))
(define (pkg-of st) (edit-state->package st))
(define (part-str st name) (bytes->string/utf-8 (package-ref (pkg-of st) name)))
(define (body-str st) (part-str st "word/document.xml"))
(define (count-rx rx s) (length (regexp-match* rx s)))
(define (refused? thunk) (with-handlers ([exn:fail:docx-op? (lambda (e) #t)]) (thunk) #f))
(define (texts st) (map comment-text (docx-comments (reload st))))

(define base (st-of (string-append (p "A1" (r "The fee is fifty dollars.")) (p "B2" (r "Second.")))))
(define (with-comment) (op1 add-comment base '(("A1" . 4) . ("A1" . 7)) "Is this right?" #:author "Pat Lee" #:date "2026-10-18T09:00:00Z"))

(test-case "reply: its own comment under the top one, markers beside the top's, commentsExtended created; undo restores the package"
  (define s1 (with-comment))
  (define s2 (op1 reply-to-comment s1 "1" "Yes, checked." #:author "Sam Wu" #:date "2026-10-19T09:00:00Z"))
  (define cs (docx-comments (reload s2)))
  (check-equal? (map comment-text cs) '("Is this right?" "Yes, checked."))
  (check-equal? (map comment-parent cs) (list #f (comment-id (car cs))))
  (check-equal? (map comment-author cs) '("Pat Lee" "Sam Wu"))
  (check-equal? (map comment-anchor cs) '("fee" "fee") "the reply is anchored where its parent is")
  (check-equal? (length (comment-threads cs)) 1)
  (define b (body-str s2))
  (check-true (regexp-match? #px"commentRangeStart w:id=\"1\"/><w:commentRangeStart w:id=\"2\"/>" b))
  (check-true (regexp-match? #px"commentRangeEnd w:id=\"1\"/><w:commentRangeEnd w:id=\"2\"/>" b))
  (check-equal? (count-rx #rx"commentReference" b) 2)
  (check-not-false (member "word/commentsExtended.xml" (package-names (pkg-of s2))))
  (check-true (regexp-match? #rx"commentsExtended[+]xml" (part-str s2 "[Content_Types].xml")))
  (check-true (regexp-match? #rx"2011/relationships/commentsExtended" (part-str s2 "word/_rels/document.xml.rels")))
  ;; a reply to a reply stays in the thread, parented to the top
  (define s3 (op1 reply-to-comment s2 "2" "Thanks." #:author "Pat Lee"))
  (define cs3 (docx-comments (reload s3)))
  (check-equal? (map comment-parent cs3) (list #f (comment-id (car cs3)) (comment-id (car cs3))))
  (check-equal? (map (lambda (c) (map comment-text c)) (comment-threads cs3)) '(("Is this right?" "Yes, checked." "Thanks.")))
  (define-values (u1 c1) (undo s3))
  (define-values (u2 c2) (undo u1))
  (define-values (u3 c3) (undo u2))
  (check-equal? (edit-state->bytes u3) (docx->bytes (edit-state-docx base)) "undone to the original package")
  (check-true (refused? (lambda () (reply-to-comment s1 "99" "x" #:author "A")))))

(define old-comments
  (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n<w:comments " wml-namespaces ">"
                 "<w:comment w:id=\"1\" w:author=\"Old\" w:date=\"2026-01-01T00:00:00Z\" w:initials=\"O\"><w:p><w:r><w:t>earlier note</w:t></w:r></w:p></w:comment></w:comments>"))

(test-case "reply to a comment whose range begins and ends between paragraphs, as Word writes it for a whole one"
  (define comments (string-append "<?xml version=\"1.0\"?><w:comments " wml-namespaces "><w:comment w:id=\"3\" w:author=\"Pat Lee\"><w:p><w:r><w:t>Why?</w:t></w:r></w:p></w:comment></w:comments>"))
  (define st (st-of (string-append "<w:commentRangeStart w:id=\"3\"/>" (p "A1" (r "One")) "<w:commentRangeEnd w:id=\"3\"/>" (p "B2" "<w:r><w:commentReference w:id=\"3\"/></w:r>" (r "Two")))
                    #:parts (list (cons "word/comments.xml" comments))))
  (define b (body-str (op1 reply-to-comment st "3" "So." #:author "Sam Wu" #:date "2026-10-19T09:00:00Z")))
  (for ([mark '("RangeStart" "RangeEnd" "Reference")])
    (check-equal? (length (remove-duplicates (regexp-match* (pregexp (string-append "<w:comment" mark " w:id=\"([0-9]+)\"")) b #:match-select cadr))) 2 mark)))

(test-case "reply to a comment with no paragraph id (another writer's): it gets one so the thread can be named"
  (define st (st-of (p "A1" "<w:commentRangeStart w:id=\"1\"/>" (r "abc") "<w:commentRangeEnd w:id=\"1\"/><w:r><w:commentReference w:id=\"1\"/></w:r>")
                    #:parts (list (cons "word/comments.xml" old-comments))))
  (define s (op1 reply-to-comment st "1" "Noted." #:author "New Person"))
  (define cs (docx-comments (reload s)))
  (check-not-false (comment-para-id (car cs)))
  (check-equal? (map comment-parent cs) (list #f "1"))
  (check-equal? (map comment-text cs) '("earlier note" "Noted.")))

(test-case "resolve and reopen: w15:done on the whole thread, as Word writes it; no change is no new state"
  (define s2 (op1 reply-to-comment (with-comment) "1" "Yes." #:author "Sam Wu"))
  (define done (op1 set-comment-done s2 "1" #t))
  (define cs (docx-comments (reload done)))
  (check-equal? (map comment-done? cs) '(#t #t))
  (check-equal? (count-rx #rx"w15:done=\"1\"" (part-str done "word/commentsExtended.xml")) 2)
  (define-values (same c) (set-comment-done done "2" #t))
  (check-eq? same done "resolving a resolved thread (by its reply's id) changes nothing")
  (define open (op1 set-comment-done done "2" #f))
  (check-equal? (map comment-done? (docx-comments (reload open))) '(#f #f))
  (define-values (u cu) (undo (op1 set-comment-done (with-comment) "1" #t)))
  (check-equal? (edit-state->bytes u) (edit-state->bytes (with-comment)))
  ;; resolving a comment that has never had a commentsExtended entry creates the part
  (define fresh (op1 set-comment-done (with-comment) "1" #t))
  (check-equal? (map comment-done? (docx-comments (reload fresh))) '(#t)))

(test-case "edit: new words, the same author, date, anchor and thread"
  (define s2 (op1 reply-to-comment (with-comment) "1" "Yes." #:author "Sam Wu"))
  (define s3 (op1 edit-comment s2 "1" "Is this right?\nPlease check."))
  (define cs (docx-comments (reload s3)))
  (check-equal? (map comment-text cs) '("Is this right?\nPlease check." "Yes."))
  (check-equal? (map comment-parent cs) (list #f (comment-id (car cs))) "the reply still finds its parent")
  (check-equal? (comment-author (car cs)) "Pat Lee")
  (check-equal? (comment-date (car cs)) "2026-10-18T09:00:00Z")
  (check-equal? (comment-anchor (car cs)) "fee")
  (define-values (same c) (edit-comment s3 "1" "Is this right?\nPlease check."))
  (check-eq? same s3))

(test-case "delete: a reply alone; a top comment with its replies; markers, entries and parts go; undo brings them back"
  (define s2 (op1 reply-to-comment (with-comment) "1" "Yes." #:author "Sam Wu"))
  (define s3 (op1 reply-to-comment s2 "1" "Also." #:author "Sam Wu"))
  (define no-reply (op1 delete-comment s3 "2"))
  (check-equal? (texts no-reply) '("Is this right?" "Also."))
  (check-equal? (count-rx #rx"commentReference" (body-str no-reply)) 2)
  (check-false (regexp-match? #rx"w:id=\"2\"" (body-str no-reply)))
  (define none (op1 delete-comment s3 "1"))
  (check-equal? (texts none) '())
  (check-false (regexp-match? #rx"comment(Range|Reference)" (body-str none)) "no marker is left")
  (check-equal? (count-rx #rx"commentEx " (part-str none "word/commentsExtended.xml")) 0)
  (check-equal? (docx-comments (reload none)) '())
  (check-equal? (document-text (reload none)) (document-text (edit-state-docx base)) "the text is untouched")
  (define-values (back cb) (undo none))
  (check-equal? (length (docx-comments (reload back))) 3)
  (check-true (refused? (lambda () (delete-comment s3 "42")))))

(test-case "delete: markers inside a hyperlink and a table cell; the newer parts lose their entries"
  (define ids "<?xml version=\"1.0\"?><w16cid:commentsIds xmlns:w16cid=\"http://schemas.microsoft.com/office/word/2016/wordml/cid\"><w16cid:commentId w16cid:paraId=\"0A000001\" w16cid:durableId=\"11111111\"/><w16cid:commentId w16cid:paraId=\"0A000002\" w16cid:durableId=\"22222222\"/></w16cid:commentsIds>")
  (define ext "<?xml version=\"1.0\"?><w16cex:commentsExtensible xmlns:w16cex=\"http://schemas.microsoft.com/office/word/2018/wordml/cex\"><w16cex:commentExtensible w16cex:durableId=\"11111111\" w16cex:dateUtc=\"2026-10-01T00:00:00Z\"/><w16cex:commentExtensible w16cex:durableId=\"22222222\" w16cex:dateUtc=\"2026-10-01T00:00:00Z\"/></w16cex:commentsExtensible>")
  (define cx "<?xml version=\"1.0\"?><w15:commentsEx xmlns:w15=\"http://schemas.microsoft.com/office/word/2012/wordml\"><w15:commentEx w15:paraId=\"0A000001\" w15:done=\"0\"/><w15:commentEx w15:paraId=\"0A000002\" w15:done=\"1\"/></w15:commentsEx>")
  (define comments
    (string-append "<?xml version=\"1.0\"?><w:comments " wml-namespaces ">"
                   "<w:comment w:id=\"0\" w:author=\"A\" w:initials=\"A\" w:date=\"2026-10-01T00:00:00Z\"><w:p w14:paraId=\"0A000001\"><w:r><w:t>one</w:t></w:r></w:p></w:comment>"
                   "<w:comment w:id=\"5\" w:author=\"B\" w:initials=\"B\" w:date=\"2026-10-01T00:00:00Z\"><w:p w14:paraId=\"0A000002\"><w:r><w:t>two</w:t></w:r></w:p></w:comment></w:comments>"))
  (define body (string-append "<w:p w14:paraId=\"A1\"><w:hyperlink w:anchor=\"x\"><w:commentRangeStart w:id=\"0\"/>" (r "link") "<w:commentRangeEnd w:id=\"0\"/><w:r><w:commentReference w:id=\"0\"/></w:r></w:hyperlink></w:p>"
                              "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol w:w=\"100\"/></w:tblGrid><w:tr><w:tc><w:p w14:paraId=\"C1\"><w:commentRangeStart w:id=\"5\"/>" (r "cell") "<w:commentRangeEnd w:id=\"5\"/><w:r><w:commentReference w:id=\"5\"/></w:r></w:p></w:tc></w:tr></w:tbl>"))
  (define raw (read-package (docx-bytes body #:parts (list (cons "word/comments.xml" comments) (cons "word/commentsExtended.xml" cx)
                                                         (cons "word/commentsIds.xml" ids) (cons "word/commentsExtensible.xml" ext)))))
  ;; the parts are found only when related, as Word relates them
  (define rels (bytes->string/utf-8 (package-ref raw "word/_rels/document.xml.rels")))
  (define (rel id type target) (format "<Relationship Id=\"~a\" Type=\"~a\" Target=\"~a\"/>" id type target))
  (define rels2 (string-replace rels "</Relationships>"
                                (string-append (rel "rId91" "http://schemas.microsoft.com/office/2011/relationships/commentsExtended" "commentsExtended.xml")
                                               (rel "rId92" "http://schemas.microsoft.com/office/2016/09/relationships/commentsIds" "commentsIds.xml")
                                               (rel "rId93" "http://schemas.microsoft.com/office/2018/08/relationships/commentsExtensible" "commentsExtensible.xml")
                                               (if (regexp-match? #rx"relationships/comments\"" rels) ""
                                                   (rel "rId94" "http://schemas.openxmlformats.org/officeDocument/2006/relationships/comments" "comments.xml"))
                                               "</Relationships>")))
  (define st (make-edit-state (open-docx (package->bytes (package-set raw "word/_rels/document.xml.rels" (string->bytes/utf-8 rels2))))))
  (check-equal? (length (docx-comments (edit-state-docx st))) 2)
  (define s1 (op1 delete-comment st "0"))
  (define s2 (op1 delete-comment s1 "5"))
  (check-equal? (texts s2) '())
  (check-false (regexp-match? #rx"comment(Range|Reference)" (body-str s2)))
  (define s1x (part-str s1 "word/commentsExtended.xml"))
  (check-false (regexp-match? #rx"0A000001" s1x))
  (check-true (regexp-match? #rx"0A000002" s1x) "the other comment's entries stay")
  (check-false (regexp-match? #rx"11111111" (part-str s1 "word/commentsIds.xml")))
  (check-false (regexp-match? #rx"11111111" (part-str s1 "word/commentsExtensible.xml")))
  (check-true (regexp-match? #rx"22222222" (part-str s1 "word/commentsExtensible.xml")))
  (check-false (regexp-match? #rx"0A00000" (part-str s2 "word/commentsExtended.xml")))
  (check-true (regexp-match? #rx"link" (body-str s2)) "the commented text stays")
  (check-true (regexp-match? #rx"cell" (body-str s2))))

(test-case "the operations work with Track Changes on, and write no revision"
  (define s0 (set-tracking (with-comment) (tracking-handlers "Pat Lee")))
  (define s1 (op1 reply-to-comment s0 "1" "Yes." #:author "Sam Wu"))
  (define s2 (op1 set-comment-done s1 "1" #t))
  (define s3 (op1 edit-comment s2 "1" "Reworded."))
  (check-equal? (map comment-text (docx-comments (reload s3))) '("Reworded." "Yes."))
  (check-false (regexp-match? #rx"w:ins |w:del " (body-str s3)))
  (check-equal? (texts (op1 delete-comment s3 "2")) '("Reworded.")))
