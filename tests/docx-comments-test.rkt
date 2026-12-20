#lang racket/base
;; A Word document's comments and tracked changes in the shared Comments panel
;; (rackmac/docx-comments.rkt; docs/RICH-DOCUMENTS-DESIGN.md §8, rd-comments-pane): threads with
;; their replies (each keeping its w:id) and resolved state, tracked changes as suggestions with a
;; detail, (block-id . offset) anchors; selecting a thread selects its range and moving the
;; selection finds the threads under it; nothing can be changed, with the read-only reason.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/string racket/file racket/runtime-path racket/date
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         "../rackmac/annotations.rkt" "../rackmac/ext/comments/annotation-panel.rkt" "../rackmac/document.rkt"
         "../rackmac/ext/word/lang-docx.rkt" "../rackmac/ext/word/docx-comments.rkt"
         "../rackmac-docx/tests/build.rkt")

(define-runtime-path corpus "../rackmac-docx/tests/corpus")
(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))

(define (comment-xml id author para-id text)
  (format "<w:comment w:id=\"~a\" w:author=\"~a\" w:initials=\"~a\" w:date=\"2026-10-0~aT10:00:00Z\"><w:p w14:paraId=\"~a\"><w:r><w:t>~a</w:t></w:r></w:p></w:comment>"
          id author (substring author 0 1) (add1 id) para-id text))

(define threaded
  (let ()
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
    (define body (string-append "<w:p w14:paraId=\"11111111\"><w:commentRangeStart w:id=\"0\"/><w:commentRangeStart w:id=\"3\"/><w:r><w:t>The Fee</w:t></w:r>"
                                "<w:commentRangeEnd w:id=\"3\"/><w:r><w:t xml:space=\"preserve\"> is due.</w:t></w:r><w:commentRangeEnd w:id=\"0\"/>"
                                "<w:r><w:commentReference w:id=\"0\"/></w:r></w:p>"
                                "<w:p w14:paraId=\"22222222\"><w:r><w:t xml:space=\"preserve\">Pay </w:t></w:r>"
                                "<w:ins w:id=\"9\" w:author=\"Ann\" w:date=\"2026-10-05T12:30:00Z\"><w:r><w:t>promptly</w:t></w:r></w:ins>"
                                "<w:r><w:rPr><w:b/><w:rPrChange w:id=\"10\" w:author=\"Bob\" w:date=\"2026-10-06T00:00:00Z\"><w:rPr/></w:rPrChange></w:rPr><w:t xml:space=\"preserve\"> now</w:t></w:r></w:p>"))
    (docx-bytes body #:parts (list (cons "word/comments.xml" comments) (cons "word/commentsExtended.xml" ext)))))

(define (open-bytes! bs)
  (define p (make-temporary-file "rackmac-comments~a.docx"))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-bytes bs o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (values b (current-document) p))

(test-case "threads, replies with their ids, resolved state, and changes as suggestions"
  (define-values (b d p) (open-bytes! threaded))
  (define as (document-annotations b))
  (define comments (filter (lambda (a) (eq? (annotation-kind a) 'comment)) as))
  (check-equal? (map annotation-text comments) '("Narrow this." "Typo."))
  (check-equal? (map annotation-state comments) '(open resolved))
  (check-equal? (map annotation-author comments) '("Roe" "Doe"))
  (check-equal? (map reply-text (annotation-replies (car comments))) '("Agreed." "Done in v3.") "a reply to a reply stays in its thread")
  (check-equal? (map reply-id (annotation-replies (car comments))) '("1" "2") "each reply keeps its w:id")
  (check-equal? (annotation-time (car comments)) (find-seconds 0 0 10 1 10 2026 #f))
  (check-equal? (anchor-locator (annotation-anchor (car comments))) '(("11111111" . 0) . ("11111111" . 15)))
  (check-equal? (anchor-locator (annotation-anchor (cadr comments))) '(("11111111" . 0) . ("11111111" . 7)))
  (check-false (anchor-stale? (annotation-anchor (car comments))))
  (define suggestions (filter (lambda (a) (eq? (annotation-kind a) 'suggestion)) as))
  (check-equal? (map annotation-author suggestions) '("Ann" "Bob"))
  ;; Word's words for the kind, with the text; then the colour the view draws the author's changes in
  ;; (Bob only reformatted: a formatting change has no author colour in the view)
  (check-equal? (map annotation-detail suggestions) '("Inserted “promptly”\nShown in red." "Formatted “now”"))
  (check-equal? (annotation-replacement (car suggestions)) "promptly")
  (check-equal? (map annotation-outcome suggestions) '(#f #f) "pending changes have no outcome")
  (check-equal? (annotation-summary b (car suggestions)) "Inserted “promptly”")
  (kill-buffer! b) (delete-file p))

(test-case "selecting a thread selects its range, and the selection finds its threads"
  (define-values (b d p) (open-bytes! threaded))
  (define fee (findf (lambda (a) (equal? (annotation-text a) "Typo.")) (document-annotations b)))
  (reveal-annotation! b fee)
  (check-equal? (list (send d get-start-position) (send d get-end-position)) '(0 7))
  (send d set-position 2)
  (check-equal? (sort (annotation-ids-at-selection b) string<?) '("0" "3") "both comments cover “The Fee”")
  (send d set-position 10)
  (check-equal? (annotation-ids-at-selection b) '("0"))
  (send d set-position 20 25)
  (check-equal? (annotation-ids-at-selection b) '("s1") "the insertion")
  (kill-buffer! b) (delete-file p))

(test-case "a read-only document: nothing can be changed, Accept and Reject off"
  (define-values (b d p) (open-bytes! threaded))
  (check-eq? (annotations-editable b) #t "a .docx is not read-only for reviewing (#526)")
  (send b set-read-only! "Read-only: Word has this document open.")
  (check-equal? (annotations-editable b) "Read-only: Word has this document open.")
  (define s (findf (lambda (a) (eq? (annotation-kind a) 'suggestion)) (document-annotations b)))
  (check-false (can-accept? b s))
  (check-exn exn:fail? (lambda () (accept-suggestion! b s)))
  (check-equal? (send d document-text) "The Fee is due.\nPay promptly now" "the document is unchanged")
  (kill-buffer! b) (delete-file p))

(test-case "the corpus redline: its two comments and four changes"
  (define b (open-file! (build-path corpus "pandoc-redline.docx")))
  (set-current-buffer! b)
  (define as (document-annotations b))
  (check-equal? (map annotation-author (filter (lambda (a) (eq? (annotation-kind a) 'comment)) as)) '("A. Doe" "J. Roe"))
  (check-equal? (length (filter (lambda (a) (eq? (annotation-kind a) 'suggestion)) as)) 4)
  (kill-buffer! b))

(test-case "dates as Word writes them"
  (check-equal? (docx-time "2026-10-01T10:00:00Z") (find-seconds 0 0 10 1 10 2026 #f))
  (check-false (docx-time #f))
  (check-false (docx-time "yesterday")))
