#lang racket/base
;; PDF files in Rackmac, opened and looked at as a person does, with a stand-in for the program that reads PDF (rackmac-pdf/tests/stand-in.rkt). The part is not among
;; those that are shipped until there is such a program, so it is loaded here.
(require "isolated.rkt" "support.rkt" rackunit compiler/find-exe racket/file racket/list racket/match
                  (only-in "../../rally/rally/element.rkt" root-edits shortcut-mod)
         (only-in "../../rally/rally/main.rkt" request-clipboard-text set-clipboard-text! window-root)
         (only-in "../../rally/rally/platform/files.rkt" current-files-backend test-files-calls)
         (only-in "../../rally/rally/test.rkt" click! find find-all press! [type! type-text!] window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../../rackmac-pdf/main.rkt" "../../rackmac-pdf/tests/stand-in.rkt"
         "../files.rkt" (only-in "../outline.rkt" headings-in outline-entry-title) "../pdf.rkt" "../pdf-program.rkt" "../start.rkt" (only-in "../window.rkt" open-shell!) "../workspace.rkt")
(start-shell!)
(define seen #f)
(define-command (which-system) #:title "Which" #:help "Says what stands for the system." (set! seen (current-files-backend)))
(void (run! (new-file!) 'which-system))
(unless (and seen (eq? seen (current-files-backend))) (error "a command would reach the real system: see isolated.rkt"))
(close-all!)
(use-pdf-program!
 (lambda ()
   (define-values (p out in err) (subprocess #f #f #f (find-exe) stand-in-program))
   (program in out err p (lambda () (subprocess-kill p #t)))))
(void (load-approved! (build-path shipped-folder "pdf")))

(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell))
(define (says? rx) (frame!) (pair? (find-all shell #:name rx)))
(define (until-says what) (until what (if (procedure? what) what (lambda () (says? what)))))
;; The line above the pages, and not the pages, which have such names too.
(define ((at-page n)) (frame!) (= (length (find-all shell #:name (format "Page ~a of 3" n))) 2))
(define-values (at-page-1 at-page-2 at-page-3) (values (at-page 1) (at-page 2) (at-page 3)))
(define (opened name . said) (open-file! (put! name (apply stand-in-file said))))
(define (press-find!) (press! shell (list (shortcut-mod) #\f)) (frame!))
(define book '((outline (1 "Start" 0 #f) (2 "Later" 2 100))
               (page 200 300 (words "Hello world" 15 30) (link (15 60 75 75) "https://example.com/") (words "Click me" 15 60) (link (15 90 75 105) "file:///etc/passwd"))
               (page 200 300 (words "world peace" 15 30)) (page 200 300 (words "The end" 15 150))))

(test-case "a PDF file shows its pages, has the keyboard, and is not changed"
  (define view (apply opened "Book.PDF" book))
  (until-says at-page-1)
  (check-false (unsaved? view))
  (check-equal? (run! view 'pdf-go-to-page 3) 'done)
  (until-says at-page-3)
  (press! shell 'home)
  (until-says at-page-1)
  (check-equal? (run! view 'pdf-fit-page) 'done)
  (check-equal? (file->bytes (file "Book.PDF")) (apply stand-in-file book))
  (close-all!))

(test-case "a file that asks readers not to copy says so and is copied from all the same, and the line can be closed"
  (define asks #rx"^The author of this file asks readers not to ")
  (void (opened "asks.pdf" '(restricted "print" "copy" "fill") '(page 200 300 (words "Hello world" 15 30))))
  (until-says #rx"^The author of this file asks readers not to copy from it or print it[.] Rackmac leaves that to you[.]$")
  (define (copied) (define got #f) (request-clipboard-text (lambda (t) (set! got t))) (turns) got)
  (set-clipboard-text! "before")
  ;; the pages get it just after they show
  (until "the keyboard" (lambda () (frame!) (pair? (find-all shell #:name "PDF file" #:states '(focused)))))
  (define (copy-offered?) (hash-ref (root-edits (window-root shell)) 'copy #f))       ; as Copy in the Edit menu shows
  (check-false (copy-offered?))
  (press! shell (list (shortcut-mod) #\a))
  (check-true (copy-offered?))
  (press! shell (list (shortcut-mod) #\c))
  (until "the copy" (lambda () (frame!) (equal? (copied) "Hello world")))
  (click! (find shell #:role 'button #:name "Close Note"))
  (check-false (says? asks))
  (close-all!)
  (void (opened "print.pdf" '(restricted "print") '(page 200 300)))
  (until-says #rx"asks readers not to print it[.]")
  (close-all!)
  (void (opened "free.pdf" '(page 200 300)))
  (until-says #rx"^Page 1 of 1$")
  (check-false (says? asks))
  (close-all!))

(test-case "the outline goes to a page"
  (define view (apply opened "outline.pdf" book))
  (until-says at-page-1)
  (define all (until "the headings" (lambda () (let ([h (headings-in (current-workspace) view)]) (and (pair? h) h)))))
  (check-equal? (map outline-entry-title all) '("Start" "Later"))
  (check-equal? (run! view 'go-to-heading (second all)) 'done)
  (until-says at-page-3)
  (close-all!))

(test-case "Find"
  (void (apply opened "find.pdf" book))
  (until-says at-page-1)
  (press-find!)
  (type-text! shell "world")
  (until-says #rx"^1 of 2$")
  (press! shell 'enter)
  (until-says #rx"^2 of 2$")
  (until-says at-page-2)
  (type-text! shell "x")
  (until-says #rx"^No match$")
  (close-all!))

(test-case "a file with a password asks for it, and then shows"
  (define view (opened "locked.pdf" '(password "tea") '(outline (1 "One" 0 #f)) '(page 200 300)))
  (until-says #rx"^This file is protected with a password")
  (type-text! shell "coffee")
  (press! shell 'enter)
  (until-says #rx"^That is not the password")
  (type-text! shell "tea")
  (click! (find shell #:role 'button #:name "Open"))
  (until-says #rx"^Page 1 of 1$")
  (until "the headings" (lambda () (pair? (headings-in (current-workspace) view))))
  (close-all!))

(test-case "what is damaged, and what is no PDF file"
  (void (open-file! (put! "damaged.pdf" "%PDF-1.7 nothing")))
  (until-says #rx"^This file cannot be read. It is damaged")
  (close-all!)
  (check-false (answering "OK" (open-file! (put! "false.pdf" "not at all")))))

;; The middle of the page is clicked, where its link is.
;; Gives what the system was asked to open, what was said, and what was asked.
(define (after-click . link)
  (answering "OK" (void))          ; forgets what was asked before
  (define before (length (test-files-calls system)))
  (define messages-before (length (messages)))
  (void (opened "link.pdf" `(page 100 40 ,@link)))
  (until-says #rx"^Page 1 of 1$")
  ;; its links come after its pixels, so a click before that does nothing
  (define (went) (list (drop (test-files-calls system) before) (drop (messages) messages-before)))
  (until "what the click did" (lambda () (frame!) (click! (last (find-all shell #:name "Page 1 of 1"))) (frame!) (or (pair? asked) (not (equal? (went) '(() ()))))))
  (define questions asked)
  (begin0 (append (went) (list questions)) (close-all!)))
(test-case "a link to an address opens in the browser when it is clicked, and asks first where its words name another; a link to a file does not open"
  (check-equal? (after-click '(words "Click me" 25 15) '(link (0 0 100 40) "https://example.com/")) '(((open-url "https://example.com/")) () ()))
  (check-equal? (after-click '(words "Click me" 25 15) '(link (0 0 100 40) "mailto:someone@example.com")) '(((open-url "mailto:someone@example.com")) () ()))
  (check-equal? (after-click '(words "Click me" 25 15) '(link (0 0 100 40) "www.example.com/a")) '(((open-url "https://www.example.com/a")) () ()))
  (check-match (answering "Cancel" (after-click '(words "www.bank.com" 14 15) '(link (0 0 100 40) "https://example.com/"))) (list '() '() (list (regexp #rx"says .www.bank.com. and goes somewhere else"))))
  (for ([target '("file:///etc/passwd" "javascript:alert(1)" "other.pdf")])
    (check-match (after-click '(words "Click me" 25 15) `(link (0 0 100 40) ,target)) (list '() (list (regexp #rx"^This link asks for something")) '())))
  (check-match (after-click '(words "Click me" 25 15) '(link (0 0 100 40))) (list '() (list (regexp #rx"^This link asks for something")) '())))
