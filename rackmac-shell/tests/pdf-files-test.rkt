#lang racket/base
;; PDF files in Rackmac, opened and looked at as a person does, with a stand-in for the program that reads PDF (rackmac-pdf/tests/stand-in.rkt). The part is not among
;; those that are shipped until there is such a program, so it is loaded here.
(require "isolated.rkt" "support.rkt" rackunit compiler/find-exe racket/file racket/list
         (only-in "../../rally/rally/main.rkt" scroll-area-offset scroll-area? window-content window-root)
         (only-in "../../rally/rally/element.rkt" element-ancestors element-descendants element-visible? shortcut-mod)
         (only-in "../../rally/rally/platform/files.rkt" current-files-backend test-files-calls)
         (only-in "../../rally/rally/test.rkt" click! find find-all press! root-focused [type! type-text!] window-run-frame!)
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
(define (says? rx) (frame!) (pair? (filter element-visible? (find-all shell #:name rx))))
(define (until-says rx) (until rx (lambda () (says? rx))))
(define (offset) (define all (filter (lambda (e) (and (scroll-area? e) (find-pages e))) (element-descendants (window-content shell)))) (if (pair? all) (scroll-area-offset (last all)) 0))
(define (find-pages e) (pair? (find-all e #:name #rx"^Page [0-9]+ of")))
(define (opened name . said) (open-file! (put! name (apply stand-in-file said))))
(define (press-find!) (press! shell (list (shortcut-mod) #\f)) (frame!))
(define book '((outline (1 "Start" 0 #f) (2 "Later" 2 100))
               (page 200 300 (words "Hello world" 15 30) (link (15 60 75 75) "https://example.com/") (words "Click me" 15 60) (link (15 90 75 105) "file:///etc/passwd"))
               (page 200 300 (words "world peace" 15 30)) (page 200 300 (words "The end" 15 150))))

(test-case "a PDF file shows its pages, has the keyboard, and is not changed"
  (define view (apply opened "Book.PDF" book))
  (until-says #rx"^Page 1 of 3$")
  (check-false (unsaved? view))
  (check-equal? (run! view 'pdf-go-to-page 3) 'done)
  (until-says #rx"^Page 3 of 3$")
  (press! shell 'home)
  (until "the first page" (lambda () (frame!) (zero? (offset))))
  (check-equal? (run! view 'pdf-fit-page) 'done)
  (check-equal? (file->bytes (file "Book.PDF")) (apply stand-in-file book))
  (close-all!))

(test-case "the outline goes to a page"
  (define view (apply opened "outline.pdf" book))
  (until-says #rx"^Page 1 of 3$")
  (define all (until "the headings" (lambda () (let ([h (headings-in (current-workspace) view)]) (and (pair? h) h)))))
  (check-equal? (map outline-entry-title all) '("Start" "Later"))
  (check-equal? (run! view 'go-to-heading (second all)) 'done)
  (until-says #rx"^Page 3 of 3$")
  (close-all!))

(test-case "Find"
  (void (apply opened "find.pdf" book))
  (until-says #rx"^Page 1 of 3$")
  (press-find!)
  (type-text! shell "world")
  (until-says #rx"^1 of 2$")
  (press! shell 'enter)
  (until-says #rx"^2 of 2$")
  (until-says #rx"^Page 2 of 3$")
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

(test-case "nothing was opened outside Rackmac"
  (check-equal? (test-files-calls (current-files-backend)) '()))
