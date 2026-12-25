#lang racket/base
;; Web pages and RTF files as the person has them: opened through the app, in a window that is not on the screen. The files are made up here, and no link is
;; followed.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list
         (only-in "../../rally/rally/main.rkt" [document-save! save!])
         (only-in "../../rally/rally/test.rkt" window-run-frame!)
         (only-in "../../rally/rally/platform/files.rkt" current-files-backend test-files-calls)
         "../../rackmac-kernel/main.rkt" "../files.rkt" (only-in "../links.rkt" document-link-target document-link-words link-in-view link-place) "../workspace.rkt" (only-in "../window.rkt" open-shell!))
(start-shell!)

;; Asked before anything else, and nothing is opened to find out.
(define seen #f)
(define-command (which-system) #:title "Which" #:help "Says what stands for the system." (set! seen (current-files-backend)))
(void (run! (new-file!) 'which-system))
(unless (and seen (eq? seen (current-files-backend))) (error "a command would reach the real system: see isolated.rkt"))
(close-all!)

(define shell (open-shell!))
(define (opened name bytes) (or (open-file! (put! name bytes)) (error 'opened "~a was not opened: ~a ~a" name asked (messages))))
(define (record view) (view-record (current-workspace) view))
(define (kind view) (document-record-kind (record view)))
(define (derived-of view key) (until key (lambda () (hash-ref (document-record-derived (record view)) key #f))))
(define (link-at view place) (link-in-view (current-workspace) view place))
(define (frame!) (turns) (window-run-frame! shell))
(define calls-before (test-files-calls system))

(define page "<h1>Report</h1><p>See <a href=\"https://example.org/a\">the site</a> and <a href=\"javascript:alert(1)\">this</a>.</p><script>alert(1)</script><img src=\"https://example.org/a.png\"><h2>Next</h2>")

(test-case "a web page shows as a text that cannot be changed, with its headings and links, and asks nothing of the system"
  (define view (opened "Page.HTML" page))
  (frame!)
  (check-eq? (kind view) 'web-page)
  (define text (text-in view))
  (check-regexp-match #rx"Report\nSee the site and this[.]\nNext" text)
  (check-equal? (map (lambda (h) (list (first h) (second h))) (derived-of view 'web-page)) '((1 "Report") (2 "Next")))
  (define at (caar (regexp-match-positions #rx"the site" text)))
  (define link (link-at view at))
  (check-equal? (link-place (document-link-target link) #f) '(web "https://example.org/a"))
  (check-equal? (document-link-words link) "the site")
  (check-false (link-at view (caar (regexp-match-positions #rx"this[.]" text))))
  (check-exn #rx"not changed" (lambda () (run! view 'edit-text (list (list 0 0 "x")))))
  (check-equal? (text-in view) text)
  (check-false (unsaved? view))
  (check-equal? (test-files-calls system) calls-before)
  (close-all!)
  (check-equal? (file->string (file "Page.HTML")) page))

(test-case "Show as Text gives what is written in the page, to be edited and saved, and Show as Page shows it again"
  (define view (opened "edit.html" page))
  (check-equal? (run! view 'show-as-text) 'done)
  (until "the source" (lambda () (eq? (kind view) 'text)))
  (frame!)
  (check-equal? (text-in view) page)
  (check-false (unsaved? view))
  (type! view "<p>New</p>")
  (check-true (unsaved? view))
  (check-exn #rx"Save your changes first" (lambda () (run! view 'show-as-page)))
  (check-eq? (kind view) 'text)
  (save! (file-of view))
  (check-equal? (file->string (file "edit.html")) (string-append "<p>New</p>" page))
  (check-equal? (run! view 'show-as-page) 'done)
  (until "the page" (lambda () (eq? (kind view) 'web-page)))
  (frame!)
  (check-regexp-match #rx"New\nReport" (text-in view))
  (close-all!))

(test-case "a page in an encoding that cannot be written stays a page, since its text could not be saved as it was"
  (define view (opened "old.htm" #"<meta charset=windows-1251><p>\312\356\355"))
  (answering "OK" (begin (void (run! view 'show-as-text)) (frame!)))
  (check-eq? (kind view) 'web-page)
  (check-regexp-match #rx"\u041A\u043E\u043D" (text-in view))
  (check-equal? (run! view 'show-as-text) 'done "it can be asked for again")
  (answering "OK" (frame!))
  (close-all!))

(test-case "an RTF file shows as a formatted text, and has no source to show"
  (define view (opened "letter.rtf" "{\\rtf1\\ansi\\pard\\outlinelevel0 Dear all\\par\\pard Some {\\b bold} words.\\par}"))
  (frame!)
  (check-eq? (kind view) 'rtf)
  (check-equal? (text-in view) "Dear all\nSome bold words.\n")
  (check-equal? (map second (derived-of view 'rtf)) '("Dear all"))
  (check-not-equal? (run! view 'show-as-text) 'done)
  (close-all!))

(test-case "what is no RTF is not opened, and the person is told"
  (check-false (answering "OK" (open-file! (put! "false.rtf" "not at all"))))
  (check-true (or (pair? asked) (pair? (messages)))))
