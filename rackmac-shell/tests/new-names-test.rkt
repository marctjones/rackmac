#lang racket/base
;; New names for several files (rackmac #1017), as names alone.
(require rackunit racket/list "../new-names.rkt")

(test-case "what is done to all names leaves their endings"
  (check-equal? (replace-words '("Draft one.pdf" "draft.pdf" "a.Draft") "Draft" "Final") '("Final one.pdf" "draft.pdf" "a.Draft"))
  (check-equal? (replace-words '("a.pdf") "" "x") '("a.pdf"))
  (check-equal? (add-before '("a.pdf" "README") "Exhibit ") '("Exhibit a.pdf" "Exhibit README"))
  (check-equal? (add-after '("a.pdf" "README") " (signed)") '("a (signed).pdf" "README (signed)"))
  (check-equal? (number-them '("a.pdf" "b.pdf" "c.pdf") 9) '("09 a.pdf" "10 b.pdf" "11 c.pdf"))
  (check-equal? (number-them '() 1) '()))

(test-case "the day goes first: the one in the name, or else the file's own"
  (check-equal? (put-day-first '("Letter 2026-03-01.pdf" "20260401_scan.pdf" "Memo.docx" "2026-05-06 Note.md" "2026-05-06.md" "1202603011.pdf") (make-list 6 "2026-12-25"))
                '("2026-03-01 Letter.pdf" "2026-04-01 scan.pdf" "2026-12-25 Memo.docx" "2026-05-06 Note.md" "2026-05-06.md" "2026-12-25 1202603011.pdf")))

(define (problems olds news [there olds]) (problems-with (map (lambda (_) 'here) olds) olds news (lambda (_) there)))
(test-case "a name that two would have, that is taken, or that no file may have"
  (check-equal? (problems '("a.md" "b.md") '("b.md" "a.md")) '(#f #f) "they change places")
  (check-equal? (problems '("a.md") '("A.md")) '(#f))
  (check-equal? (map string? (problems '("a.md" "b.md" "c.md") '("X.md" "x.md" "c.md"))) '(#t #t #f))
  (check-equal? (map string? (problems '("a.md" "b.md") '("b.md" "b.md"))) '(#t #t) "one of them keeps its name")
  (check-regexp-match #rx"already" (first (problems '("a.md") '("C.MD") '("a.md" "c.md"))))
  (check-regexp-match #rx"ending" (first (problems '("a.md") '("b"))))
  (check-true (string? (first (problems '("a.md") '("b:c.md")))))
  (check-equal? (problems-with '(one two) '("a" "b") '("c" "c") (lambda (_) '())) '(#f #f) "in other folders"))

;; What a disk has after the renames, which raise when a name is taken.
(define (after names pairs)
  (for/fold ([names names]) ([p (in-list pairs)])
    (check-not-false (member (first p) names))
    (when (member (second p) names) (fail "the name is taken"))
    (cons (second p) (remove (first p) names))))
(test-case "none takes a name that another still has"
  (define (run . pairs) (sort (after (map first pairs) (in-turn pairs values (lambda (old) (string-append "." old)))) string<?))
  (check-equal? (run '("1" "2") '("2" "3") '("3" "4")) '("2" "3" "4"))
  (check-equal? (run '("a" "b") '("b" "a")) '("a" "b"))
  (check-equal? (run '("a" "b") '("b" "c") '("c" "a") '("x" "y") '("p" "q") '("q" "p")) '("a" "b" "c" "p" "q" "y"))
  (check-equal? (in-turn '() values values) '())
  (check-equal? (in-turn '(("a" "A")) string-foldcase values) '(("a" "A"))))
