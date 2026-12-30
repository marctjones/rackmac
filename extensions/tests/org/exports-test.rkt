#lang racket/base
;; The commands that export an Org file, as a person uses them. In Rackmac without a window.
(require "../../../rackmac-shell/tests/isolated.rkt" "../../../rackmac-shell/tests/support.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         (only-in "../../../rally/rally/draw.rkt" fill-rect! render-picture write-picture)
         (only-in "../../../rackmac-docx/main.rkt" docx-pkg document-text open-docx) (only-in "../../../rackmac-docx/package.rkt" package-names package-ref)
         "../../../rackmac-kernel/main.rkt" "../../../rackmac-shell/files.rkt" "../../../rackmac-shell/window.rkt" "../../../rackmac-shell/workspace.rkt")
(define-runtime-path extension "../../org")
(start-shell!)
(define shell (open-shell!))
(define at (build-path test-temp-dir "parts" "org"))
(make-directory* at)
(for ([f (in-list (directory-list extension))] #:when (regexp-match? #rx"[.]rktd?$" (path->string f))) (copy-file (build-path extension f) (build-path at f)))
(void (load-approved! at #:callback-ms 100))
(void (until "the part" (lambda () (pair? (registry-entries 'document-kind 'org)))))

(void (put! "red.png" (write-picture (render-picture 20 10 (lambda (g) (fill-rect! g "#cc0000" 0 0 20 10))) 'png)))
(define words
  (string-append "#+TITLE: The shed\n* TODO Paint :home:\nThe *old* [[file:red.png]] shed, H_{2}O.[fn:1]\n- [X] brush\n* Secret :noexport:\nx\n"
                 "* Code\n#+begin_src sh :exports both\ntouch ran\n#+end_src\n\n[[file:gone.png]]\n\n[fn:1] A note.\n"))
(define view (open-file! (put! "Shed.org" words)))
(define (exported command name)
  (choosing (file name) (run! view command) (until "the file" (lambda () (file-exists? (file name)))))
  (file name))
(define (told? rx) (until "the message" (lambda () (ormap (lambda (m) (regexp-match? rx m)) (messages)))))

(test-case "as a Word file, with its picture, and what is not in it is said"
  (define d (open-docx (file->bytes (exported 'org-export-word "Shed.docx"))))
  (check-true (string-contains? (document-text d) "TODO Paint"))
  (check-true (string-contains? (document-text d) "touch ran"))
  (check-false (string-contains? (document-text d) "Secret"))
  (define main (package-ref (docx-pkg d) "word/document.xml"))
  (check-regexp-match #rx"w:vertAlign w:val=\"subscript\"/></w:rPr><w:t[^>]*>2<" main)
  (check-equal? (count (lambda (n) (regexp-match? #rx"^word/media/" n)) (package-names (docx-pkg d))) 1)
  (told? #rx"Shed.docx. is written, without the picture .gone.png., which cannot be read and a result of code, which export does not run"))
(test-case "as a web page"
  (define page (file->string (exported 'org-export-web-page "Shed.html")))
  (check-regexp-match #rx"<title>The shed</title>" page)
  (check-regexp-match #rx"<strong>TODO</strong> Paint :home:</h2>" page)
  (check-regexp-match #rx"H<sub>2</sub>O" page)
  (check-regexp-match #rx"src=\"data:image/png" page))
(test-case "as Markdown, beside which the Org file stays as it is"
  (check-regexp-match #rx"^# The shed\n\n## TODO Paint :home:\n\nThe \\*\\*old\\*\\* !\\[\\]\\(red.png\\) shed, H<sub>2</sub>O.\\[\\^1\\]\n" (file->string (exported 'org-export-markdown "Shed.md")))
  (check-equal? (file->string (file "Shed.org")) words)
  (check-false (file-exists? (file "ran"))))
(test-case "as a document for LaTeX"
  (define tex (file->string (exported 'org-export-latex "Shed.tex")))
  (check-regexp-match #rx"^[\\]documentclass\\[11pt\\]{article}\n" tex)
  (check-regexp-match #rx"H[\\]textsubscript{2}O" tex)
  (check-regexp-match #rx"[\\]includegraphics\\[[^]]*\\]{red.png}" tex)
  (check-false (string-contains? tex "Secret"))
  (check-regexp-match #rx"[\\]end{document}\n$" tex))
(test-case "with the files that it includes, and what cannot be is said"
  (make-directory* (file "parts"))
  (void (put! "parts/one.org" "* One\nSee [[file:../red.png]].\n") (put! "tool.py" "x = 1\n"))
  (define book (open-file! (put! "Book.org" "* Book\n#+INCLUDE: \"parts/one.org\"\n#+INCLUDE: \"tool.py\" src python\n#+INCLUDE: \"../outside.org\"\n#+INCLUDE: \"gone.org\"\n")))
  (choosing (file "Book.md") (run! book 'org-export-markdown) (until "the file" (lambda () (file-exists? (file "Book.md")))))
  (define made (file->string (file "Book.md")))
  (check-regexp-match #rx"^# Book\n\n## One\n\nSee !\\[\\]\\(parts/../red.png\\).\n\n```python\nx = 1\n```\n" made)
  (told? #rx"gone.org., which is not there"))
(test-case "with its sources, from a file of BibTeX beside it"
  (void (put! "refs.bib" "@book{k, author={Knuth, Donald}, title={The Book}, year=1984}\n"))
  (define essay (open-file! (put! "Essay.org" "#+bibliography: refs.bib\nSee [cite:@k p. 5].\n\n#+print_bibliography:\n")))
  (choosing (file "Essay.md") (run! essay 'org-export-markdown) (until "the file" (lambda () (file-exists? (file "Essay.md")))))
  (check-equal? (file->string (file "Essay.md")) "See (Knuth 1984, p. 5).\n\nKnuth, Donald. 1984. *The Book*.\n"))
