#lang racket/base
;; What `#+INCLUDE:` puts in the place of its line. Compared with org-export-expand-include-keyword of Emacs (org/EMACS.md); the cases here are what that showed.
(require rackunit racket/string "include.rkt" "parser.rkt")
(define sub "#+TITLE: Sub\nBefore.\n* One :x:\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\nText of one[fn:1].\n** Inner\nin\n* Two\n#+NAME: tb\n| a | 1 |\n\n[fn:1] Sub note.\n")
(define files
  (hash "sub.org" sub "code.py" "print(1)\n* star\nlast\n" "loop.org" "x\n#+INCLUDE: \"loop.org\"\n" "d/s.org" "[[file:p.png]] [[./q.txt][q]] [[/abs/z]] [[../up.org]]\n#+INCLUDE: \"e/n.org\"\n"
        "d/e/n.org" "nested [[file:t.png]]\n" "windows.org" "a\r\nb\r\n"))
(define names '("sub.org" "code.py" "loop.org" "d/s.org" "d/e/n.org" "windows.org"))
(define (file name from)
  (define path (if (eqv? from 4) (string-append "d/" name) name))
  (define text (hash-ref files path #f))
  (if text (cons (add1 (for/first ([n (in-list names)] [i (in-naturals)] #:when (string=? n path)) i)) text) "is not there"))
(define (included text)
  (define-values (its left) (with-includes (read-document text) file))
  (list (if (string? its) its (org-text-text its)) left))
(define (second-of l) (cadr l))
(define-check (check-included line wanted)
  (define its (included (string-append "* Main\n" line "\nend\n")))
  (define all (string-append "* Main\n" wanted "\nend\n"))
  (unless (equal? its (list all '())) (with-check-info (['given its] ['wanted all]) (fail-check))))

(test-case "a file goes one level deeper than the heading it is under, and its footnotes are its own"
  (check-included "#+INCLUDE: \"sub.org\""
                  "#+TITLE: Sub\nBefore.\n** One :x:\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\nText of one[fn:1-1].\n*** Inner\nin\n** Two\n#+NAME: tb\n| a | 1 |\n\n[fn:1-1] Sub note.")
  (check-included "#+INCLUDE: sub.org :minlevel 4 :lines \"3-4\"" "**** One :x:"))
(test-case "a part of a file, with the footnote it names at the end"
  (check-equal? (included "#+INCLUDE: \"sub.org::#one\" :only-contents t\n") (list "Text of one[fn:1-1].\n* Inner\nin\n\n\n[fn:1-1] Sub note.\n" '()))
  (check-included "#+INCLUDE: \"sub.org::tb\"" "#+NAME: tb\n| a | 1 |")
  (check-equal? (second-of (included "#+INCLUDE: \"sub.org::*Nope\"\n")) '("the file \u201Csub.org::*Nope\u201D, which has nothing called \u201C*Nope\u201D")))
(test-case "as a block, where what would read as Org is kept from it"
  (check-included "#+INCLUDE: \"code.py\" src python -n" "#+begin_src python -n\nprint(1)\n,* star\nlast\n#+end_src")
  (check-included "- a\n  #+INCLUDE: \"code.py\" example :lines \"-2\"" "- a\n  #+begin_example\n  print(1)\n  #+end_example")
  (check-included "#+INCLUDE: \"code.py\" quote" "#+begin_quote\nprint(1)\n* star\nlast\n#+end_quote"))
(test-case "links and files that a file names start from its own folder"
  (check-included "#+INCLUDE: \"d/s.org\"" "[[file:d/p.png]] [[file:d/q.txt][q]] [[/abs/z]] [[file:d/../up.org]]\nnested [[file:d/e/t.png]]")
  (check-included "#+INCLUDE: \"windows.org\"" "a\nb"))
(test-case "what is not there is said, and a circle ends"
  (check-equal? (included "a\n#+INCLUDE: \"gone.org\"\n") (list "a\n\n" '("the file \u201Cgone.org\u201D, which is not there")))
  (check-equal? (included "#+INCLUDE: \"loop.org\"\n") (list "x\n" '("the file \u201Cloop.org\u201D, which includes itself")))
  (check-true (string-contains? (car (second-of (included "#+INCLUDE: \"https://example.org/a\"\n"))) "does not fetch it")))
(test-case "under a heading that is commented out, and in a block, the line stays"
  (for ([text (in-list '("* COMMENT a\n#+INCLUDE: \"gone.org\"\n" "#+begin_example\n#+INCLUDE: \"gone.org\"\n#+end_example\n"))])
    (check-equal? (included text) (list text '()))))
