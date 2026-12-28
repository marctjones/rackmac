#lang racket/base
;; Print and Export as PDF (rackmac #777, #902). Nothing reaches a printer: the window is not on the screen, and its print dialog answers what the test says.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path
         (only-in "../../rally/rally/main.rkt" print-page-draw print-page-height print-page-width)
         (only-in "../../rally/rally/test.rkt" current-print-answer)
         (only-in "../../rally/rally/draw.rkt" fill-rect! picture-pixels render-picture write-picture)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../folders.rkt" (only-in "../outline.rkt" headings-in) "../printing.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")
(define printed-so-far '())      ; (cons title pages) of each time the dialog was asked for
;; By a command, since what a command leaves for later runs with the parameters of the kernel's own thread.
(define-command (stand-in) #:title "Stand In" #:help "Answers the print dialog."
  (current-print-answer (lambda (title pages) (set! printed-so-far (cons (cons title pages) printed-so-far)) #t)))
(start-shell!)
(void (open-shell!))
(void (run! #f 'stand-in))
(define (opened name text) (open-file! (put! name text)))
(define (record view) (view-record (current-workspace) view))
(define (pages view)
  (define made #f)
  (pages-of (record view) (current-workspace) view (lambda (its) (set! made its)) raise)
  (until "the pages" (lambda () made)))
(define (as-picture page)
  (render-picture (inexact->exact (ceiling (print-page-width page))) (inexact->exact (ceiling (print-page-height page))) (print-page-draw page) #:scale 2))
;; how many of the pixels are not white, or see-through, of those that are at least so far to the right, as a part of the width
(define (inked page [from 0])
  (define-values (across _down pixels) (picture-pixels (as-picture page)))
  (for/sum ([at (in-range 0 (bytes-length pixels) 4)] [n (in-naturals)] #:when (>= (remainder n across) (* from across)))
    (if (and (positive? (bytes-ref pixels (+ at 3))) (for/or ([i 3]) (< (bytes-ref pixels (+ at i)) 200))) 1 0)))
(define (printed view)
  (set! printed-so-far '())
  (run! view 'print-document)
  (until "the dialog" (lambda () (pair? printed-so-far)))
  (first printed-so-far))

(test-case "Print gives the system's dialog the pages, under the name of the document"
  (define view (opened "Letter.md" "# Dear Ann\n\nThank you.\n"))
  (define its (printed view))
  (check-equal? (car its) "Letter")
  (check-equal? (length (cdr its)) 1)
  (check-true (< 500 (inked (second its)) 60000) "words on white paper, and no dark page"))

(test-case "a long text goes over more pages, and each has something on it"
  (define its (pages (opened "long.txt" (apply string-append (for/list ([n 200]) (format "Line ~a of the text\n" n))))))
  (check-true (> (length its) 2))
  (for ([page (in-list its)])
    (check-true (> (inked page) 300))
    (check-equal? (inked page 95/100) 0 "no scroll bar")))

(test-case "a table of a note is on the paper, with what is in its cells"
  (define (table-of words) (first (pages (opened (string-append words ".md") (format "| ~a | b |\n|---|---|\n| 1 | 2 |\n" words)))))
  (define-values (short long) (values (inked (table-of "i")) (inked (table-of "mmmmmmmmmmmmmmmm"))))
  (check-true (> short 1000) "its lines")
  (check-true (> long (+ short 500))))

(test-case "a picture is read before the page is made, and is there at 96 of its pixels to the inch"
  (put! "red.png" (write-picture (render-picture 200 100 (lambda (g) (fill-rect! g "#cc0000" 0 0 200 100)))))
  (define page (first (pages (opened "picture.md" "![a red one](red.png)\n"))))
  (check-= (inked page) (* 200 100 3/4 3/4 4) 600))

(test-case "a note that has just been opened, or typed into, is printed as it looks, and not with its marks"
  (define view (opened "Marks.md" (string-append (make-string 60 #\*) "\n")))         ; a line across the page
  (define line (inked (first (pages view))))
  (type! view "\n")
  (check-= (inked (first (pages view))) line 50))

(test-case "what a view has collapsed is on the paper all the same"
  (define view (opened "Folds.md" "# One\n\nfirst words\n\n# Two\n\nsecond words\n"))
  (until "the outline" (lambda () (= 2 (length (headings-in (current-workspace) view)))))
  (define whole (inked (first (pages view))))
  (check-equal? (run! view 'collapse-all) 'done)
  (check-equal? (length (view-state-folds (view-of (current-workspace) view))) 2)
  (check-equal? (inked (first (pages view))) whole))

(test-case "a list of other notes has its answer on the paper"
  (define notes (build-path (path-only (put! "beside.txt" "")) "Printed notes"))
  (make-directory* notes)
  (display-to-file "- [ ] Call the printer about the paper\n- [ ] Order ink\n" (build-path notes "Tasks.md"))
  (define view (opened "list.md" "```view\ntasks\n```\n"))
  (define without (inked (first (pages view))))
  (void (choosing notes (run! #f 'add-notes-folder)))
  (define with (inked (first (pages view))))
  (check-true (> with (+ without 1000)) (format "~a without the folder, ~a with it" without with)))

(test-case "the size of the text on the screen is not that of the paper"
  (define view (opened "size.txt" (apply string-append (for/list ([n 120]) "words\n"))))
  (define before (length (pages view)))
  (set-setting! 'editor.text-size 300)
  (check-equal? (length (pages view)) before)
  (set-setting! 'editor.text-size 100))

(test-case "Export as PDF writes the pages, and leaves the document as it is"
  (define view (opened "plan.py" "def f():\n    return 1\n"))
  (choosing (file "plan.pdf")
    (run! view 'export-as-pdf)
    (until "the file" (lambda () (file-exists? (file "plan.pdf")))))
  (check-regexp-match #rx#"^%PDF-" (file->bytes (file "plan.pdf")))
  (check-equal? (document-record-source (record view)) (file "plan.py")))

(test-case "no PDF takes the place of a document that is open"
  (define view (opened "kept.txt" "mine"))
  (choosing (file "kept.txt")
    (run! view 'export-as-pdf)
    (until "the message" (lambda () (ormap (lambda (m) (regexp-match? #rx"is open in Rackmac" m)) (messages)))))
  (check-equal? (file->string (file "kept.txt")) "mine"))
(close-all!)
