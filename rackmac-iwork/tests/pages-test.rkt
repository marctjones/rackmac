#lang racket/base
;; Pages files, made here by hand as docs/IWORK.md describes them. None is from Pages.
(require rackunit racket/list racket/string "../pages.rkt" "../storage.rkt" "../main.rkt" "build.rkt")
(define red '((1 1) (3 1.0) (4 0.0) (5 0.0)))
(define (settings-of r key) (for/list ([s (cdr r)] #:when (if (procedure? key) (key (third s)) (equal? key (third s)))) (list (substring (car r) (first s) (second s)) (fourth s))))

(define styles
  `((20 2022 ((1 ((1 "Heading"))) (11 ((3 20.0) (5 "HelveticaNeue-Bold"))) (12 ((27 0) (28 2) (1 2) (20 9.0)))))
    (21 2022 ((1 ((1 "Body"))) (11 ((3 12.0) (5 "Georgia"))) (12 ((27 4294967295) (11 18.0) (7 36.0)))))
    (22 2022 ((1 ((3 ((1 21))))) (11 ((2 1)))))
    (23 2021 ((1 ((1 "Strong"))) (11 ((1 1) (7 ,red) (10 1)))))
    (30 2023 ((1 ((1 "Numbered"))) (11 3 2) (12 1.5 1.0) (13 0.0 18.0) (15 0 0) (16 "" "-")))
    (31 2023 ((1 ((1 "None"))) (11 0 0)))
    (32 2023 ((1 ((3 ((1 30))))) (15 13 13) (25 1 1) (11 3 3)))))

(test-case "paragraphs, letters, links and lists"
  (define text "Title\nPlain 𝒳 strong\nOne\nTwo\nbelow\nThree\nout\nagain\nlink\u2028next")
  ;; as the file counts: the 𝒳 is two
  (define (at s) (define i (caar (regexp-match-positions (regexp-quote s) text))) (+ i (if (> i 12) 1 0)))
  (define r
    (pages->text
     (pages-file styles
                 #:text `((3 ,text) (5 ,(runs '(0 20) '(6 21) (list (at "One") #f) (list (at "link") 22))) (8 ,(runs '(0 #f) (list (at "strong") 23) (list (at "\nOne") #f)))
                                    (7 ,(runs '(0 31) (list (at "One") 30) (list (at "out") 31) (list (at "again") 30) (list (at "link") 31)))
                                    (6 ,(numbers '(0 0) (list (at "below") 1) (list (at "Three") 0))) (14 ,(numbers '(0 0) (list (at "One") 4) (list (at "Two") 0)))
                                    (11 ,(runs (list (at "link") 40) (list (+ 4 (at "link")) #f)))))))
  (check-equal? (car r) "Title\nPlain 𝒳 strong\nOne\nTwo\nbelow\nThree\nout\nagain\nlink\nnext\n")
  (check-equal? (settings-of r 'heading) '(("Title" 1)))
  (check-equal? (settings-of r 'bold) '(("Title\n" #t) ("strong" #t)))
  (check-equal? (settings-of r 'word-color) '(("strong" "#ff0000")))
  (check-equal? (settings-of r 'word-position) '(("strong" super)))
  (check-equal? (settings-of r 'italic) '(("link\nnext\n" #t)) "of a style that takes after another")
  (check-equal? (map second (settings-of r 'word-font)) '("Helvetica Neue" "Georgia"))
  (check-equal? (map second (settings-of r 'word-label)) '("4." "5." "-" "6." "7."))
  (check-equal? (map second (settings-of r 'list-level)) '(1 1 2 1 1))
  (check-equal? (settings-of r 'word-break) '(("\n" line)))
  (check-equal? (settings-of r 'align) '(("\n" center)))
  (check-equal? (second (first (settings-of r 'indent-first))) 24))

(test-case "a list of levels says them all"
  (define k (open-iwork (pages-file styles #:text `((3 "a\nb\nc") (7 ,(runs '(0 32))) (6 ,(numbers '(0 0) '(2 1)))))))
  (define label-of (make-labeller k))
  (check-equal? (for/list ([p (storage-paragraphs k 2)]) (define-values (label _in _first) (label-of p)) label) '("(a)" "(a.a)" "(a.b)")))

(test-case "links, notes, comments and changes"
  (define r
    (pages->text
     (pages-file `((40 2032 ((1 ((1 "x"))) (2 "https://example.com/"))) (41 2008 ((2 ((1 42))))) (42 2001 ((3 "A note")))
                   (43 2013 ((1 ((1 44))))) (44 3056 ((1 "Is it?") (2 ,(date 86400.5)) (3 ((1 45))) (4 ((1 46))))) (45 212 ((1 "Ann"))) (46 3056 ((1 "Yes")))
                   (47 2060 ((1 1) (2 ((1 49))) (3 ,(date 0.0)))) (48 2060 ((1 2) (2 ((1 49))))) (49 2062 ((2 ((1 45)))))
                   (50 2013 ((1 ((1 51))))) (51 3056 ()))
                 #:text `((3 "See this\uE. Asked. Added. Gone. Lit") (11 ,(runs '(0 #f) '(4 40) '(8 #f))) (16 ,(runs '(8 41)))
                                     (25 ((1 ((1 ((1 11) (2 5))) (2 ((1 43)))) ((1 ((1 31) (2 3))) (2 ((1 50))))))) (21 ,(runs '(18 47) '(24 #f))) (22 ,(runs '(25 48) '(30 #f)))))))
  (check-equal? (car r) "See this\uFFFC. Asked. Added. Gone. Lit\n")
  (check-equal? (settings-of r 'link) '(("this" "https://example.com/")))
  (check-equal? (settings-of r 'word-object) '(("\uFFFC" (footnote "Footnote reference" ("1" "A note")))))
  (check-equal? (settings-of r pair?) '(("Asked" ("Ann" "2001-01-02T00:00:00Z" "Is it?" #f #f)) ("Asked" (#f #f "Yes" "43" #f))))
  (check-equal? (settings-of r 'inserted) '(("Added." ("Ann" "2001-01-01T00:00:00Z"))))
  (check-equal? (settings-of r 'deleted) '(("Gone." ("Ann" #f))))
  (check-equal? (settings-of r 'word-highlight) '(("Lit" "#ffff00"))))

(define png #"\211PNG\r\n\32\n and more")
(define things
  `((60 2003 ((1 ((1 61))))) (61 3005 ((1 ((1 ,(geometry 0.0 0.0 30.0 15.0)) (8 "A cat"))) (11 ((1 7))) (15 ((1 8)))))
    (62 2003 ((1 ((1 100))))) (63 2003 ((1 ((1 5021))))) (5021 5021 ())
    (70 2011 ((1 ((1 ((1 ,(geometry 0.0 90.0 9.0 9.0))))))  (4 ((1 71))))) (71 2001 ((3 "Lower box"))) (72 2011 ((1 ((1 ((1 ,(geometry 0.0 10.0 9.0 9.0)))))) (2 ((1 73))))) (73 2001 ((3 "Upper box\nwith two")))
    (74 3008 ((1 ((1 ,(geometry 0.0 200.0 9.0 9.0)))) (2 ((1 61)) ((1 75))))) (75 2011 ()) (76 2241 ((1 ((1 ((1 77))))))) (77 2240 ((3 ((1 78))))) (78 2052 ((2 12) (4 "Chapter One")))
    ,@(table 100 "T" 2 2 `((0 (0 . ,(cell 3 3 1))) (1 (1 . ,(cell 2 1 (real->floating-point-bytes 2.0 8 #f))))) #:lists '((4 ((1 1) (3 "Two\nlines")))))))
(define data `((7 "whole.pdf" #"%PDF") (8 "cat.png" ,png)))

(test-case "pictures, tables and what stands on the pages"
  (define r (pages->text (pages-file things #:data data #:floating '((70 72) (74))
                                     #:text `((3 "A\uFFFC\uFFFC\uFFFC\n\u4\uFFFCend") (9 ,(runs '(1 60) '(2 62) '(3 63) '(6 76)))))))
  (check-equal? (car r) (string-append "A\uFFFC\uFFFC\n" "Two\nlines\n\n\n\n2\n\n\n" "\f\n" "end\nChapter One\t12\n" "Upper box\nwith two\nLower box\n" "\f\n\uFFFC\n"))
  (check-equal? (map second (settings-of r 'word-object)) `((image "Picture" ("Data/cat.png" 40 20 "A cat" ,png)) (chart "Chart" #f) (image "Picture" ("Data/cat.png" 40 20 "A cat" ,png))))
  (check-equal? (map second (settings-of r 'ends)) '(cell-paragraph cell row cell cell row table))
  (check-equal? (length (second (first (settings-of r 'column-widths)))) 2))

(test-case "empty and damaged files"
  (check-equal? (car (pages->text (empty-pages-bytes))) "\n")
  (check-not-exn (lambda () (check-pages (empty-pages-bytes))))
  (check-exn #rx"file of Pages, and its name" (lambda () (check-iwork (empty-pages-bytes) 'numbers)))
  (random-seed 5)
  (for ([_ 500])
    (define b (pages-file (append styles things) #:data data #:floating '((70 72) (74)) #:damage (some-damage 5)
                          #:text `((3 "A\uFFFC\uFFFC\uFFFC\n\u4\uFFFCend") (5 ,(runs '(0 20) '(6 21))) (7 ,(runs '(0 30))) (9 ,(runs '(1 60) '(2 62) '(3 63) '(6 76))))))
    (define r (with-handlers ([exn:fail:user? (lambda (_) '("" . ()))]) (pages->text b)))
    (check-true (for/and ([s (cdr r)]) (<= 0 (first s) (second s) (string-length (car r))))))
  ;; a box that holds itself
  (check-true (string? (car (pages->text (pages-file '((9 2011 ((4 ((1 8))))) (8 2001 ((3 "x\uFFFCy") (9 ((1 ((1 1) (2 ((1 7))))))))) (7 2003 ((1 ((1 9)))))) #:floating '((9))))))))
