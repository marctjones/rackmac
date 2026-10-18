#lang racket/base
;; Comments: text, authors, anchors, threads and resolved state.
(require racket/list racket/runtime-path rackunit "../model.rkt" "../comments.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(test-case "the pandoc-made redline's comments and what they are anchored to"
  (define cs (docx-comments (open-docx (path->string (build-path corpus-dir "pandoc-redline.docx")))))
  (check-equal? (map comment-author cs) '("A. Doe" "J. Roe"))
  (check-equal? (map comment-text cs) '("Payment" "Each Party bears its own costs."))
  (check-equal? (map comment-anchor cs) '("Is the wire deadline realistic?" "Including expert fees?"))
  (check-equal? (map comment-date cs) '("2026-10-02T09:00:00Z" "2026-10-03T08:00:00Z"))
  (check-equal? (length (comment-threads cs)) 2))

(define (comment-xml id author para-id text)
  (format "<w:comment w:id=\"~a\" w:author=\"~a\" w:initials=\"~a\" w:date=\"2026-10-0~aT10:00:00Z\"><w:p w14:paraId=\"~a\"><w:r><w:t>~a</w:t></w:r></w:p></w:comment>"
          id author (substring author 0 1) (add1 id) para-id text))

(test-case "replies and resolved state from commentsExtended.xml"
  (define comments (string-append "<?xml version=\"1.0\"?><w:comments " wml-namespaces ">"
                                  (comment-xml 0 "Roe" "0A000001" "Narrow this.")
                                  (comment-xml 1 "Doe" "0A000002" "Agreed.")
                                  (comment-xml 2 "Roe" "0A000003" "Done in v3.")
                                  (comment-xml 3 "Doe" "0A000004" "Typo.")
                                  "</w:comments>"))
  (define ext (string-append "<?xml version=\"1.0\"?><w15:commentsEx xmlns:w15=\"http://schemas.microsoft.com/office/word/2012/wordml\">"
                             "<w15:commentEx w15:paraId=\"0A000001\" w15:done=\"0\"/>"
                             "<w15:commentEx w15:paraId=\"0A000002\" w15:paraIdParent=\"0A000001\" w15:done=\"0\"/>"
                             "<w15:commentEx w15:paraId=\"0A000003\" w15:paraIdParent=\"0A000002\" w15:done=\"0\"/>"
                             "<w15:commentEx w15:paraId=\"0A000004\" w15:done=\"1\"/>"
                             "</w15:commentsEx>"))
  (define body (string-append "<w:p><w:commentRangeStart w:id=\"0\"/><w:commentRangeStart w:id=\"3\"/><w:r><w:t>The Fee</w:t></w:r>"
                              "<w:commentRangeEnd w:id=\"3\"/><w:r><w:t xml:space=\"preserve\"> is due.</w:t></w:r><w:commentRangeEnd w:id=\"0\"/>"
                              "<w:r><w:commentReference w:id=\"0\"/></w:r></w:p>"))
  (define d (open-docx (make-package (doc-xml body) #:parts (list (cons "word/comments.xml" comments)
                                                                  (cons "word/commentsExtended.xml" ext)))))
  (define cs (docx-comments d))
  (check-equal? (map comment-parent cs) '(#f "0" "1" #f))
  (check-equal? (map comment-done? cs) '(#f #f #f #t))
  (check-equal? (map comment-anchor cs) '("The Fee is due." "" "" "The Fee") "overlapping ranges both collect")
  (define threads (comment-threads cs))
  (check-equal? (map (lambda (t) (comment-text (car t))) threads) '("Narrow this." "Typo."))
  (check-equal? (map comment-text (cdr (car threads))) '("Agreed." "Done in v3.") "a reply to a reply stays in the thread"))
