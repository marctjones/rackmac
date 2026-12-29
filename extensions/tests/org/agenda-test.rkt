#lang racket/base
;; What an agenda and a search show. agenda.rktd has our own files, and what Emacs 29.3 with Org 9.6.15 made of them (agenda.el).
(require racket/file racket/list racket/runtime-path racket/string rackunit "agenda.rkt" "match.rkt" "parser.rkt")
(define-runtime-path cases "agenda.rktd")
(define today (day-number "2026-12-29"))
(define now "22:30")
(define (entries s) (entries-in (read-document s) "f"))
(define (as-emacs-says what)
  (cond [(not what) ""]
        [(eq? (first what) 'part) (format "(~a/~a):" (second what) (third what))]
        [else (define n (second what))
              (cond [(eq? (first what) 'deadline) (cond [(zero? n) "Deadline:"] [(negative? n) (format "~a d. ago:" (- n))] [else (format "In ~a d.:" n)])]
                    [(zero? n) "Scheduled:"] [else (format "Sched. ~ax:" (- n))])]))
(define (lines-of s count from)
  (define first-day (day-number from))
  (sort (for*/list ([(lines k) (in-indexed (days-of-agenda (entries s) first-day count today))] [l (in-list lines)])
          (list (+ first-day k) (and (shown-time l) (string->number (string-replace (shown-time l) ":" ""))) (as-emacs-says (shown-what l)) (entry-title (shown-entry l))))
        string<? #:key (lambda (l) (format "~s" l))))
(define (found s words)
  (define finds? (read-match words today now))
  (if (string? finds?) finds? (map entry-title (filter finds? (entries s)))))

(test-case "the agenda, the open tasks and the searches of random files are those of Emacs"
  (define all (file->value cases))
  (check-true (> (length all) 50))
  (for ([c (in-list all)])
    (define-values (s count from lines open searches) (apply values c))
    (check-equal? (lines-of s count from) lines s)
    (check-equal? (sort (for/list ([e (in-list (entries s))] #:when (and (entry-state e) (not (entry-done? e)))) (entry-title e)) string<?) (sort open string<?) s)
    (for ([m (in-list searches)]) (check-equal? (found s (first m)) (rest m) (format "~a\n~a" (first m) s)))))

(define (titles-by-day s [count 1]) (map (lambda (lines) (map (lambda (l) (entry-title (shown-entry l))) lines)) (days-of-agenda (entries s) today count today)))
(test-case "the lines of a day: by time, then what is overdue and due, planned, happens, and is due later"
  (check-equal? (titles-by-day (string-append "* TODO later\nDEADLINE: <2027-01-02 Sat>\n* fair\n<2026-12-28 Mon>--<2026-12-30 Wed>\n* TODO planned\nSCHEDULED: <2026-12-29 Tue>\n"
                                              "* TODO due\nDEADLINE: <2026-12-29 Tue>\n* TODO late\nDEADLINE: <2026-12-20 Sun>\n* call <2026-12-29 Tue 15:00>\n* lunch <2026-12-29 Tue 9:30>\n"))
                '(("lunch <2026-12-29 Tue 9:30>" "call <2026-12-29 Tue 15:00>" "late" "due" "planned" "fair" "later"))))
(test-case "where ours differs on purpose"
  ;; Emacs finds nothing with <> and a day
  (check-equal? (found "* a\nDEADLINE: <2026-12-29 Tue>\n* b\nDEADLINE: <2026-12-30 Wed>\n* c\n" "DEADLINE<>\"<today>\"") '("b"))
  ;; Emacs gives a date without a time that of another date in the title
  (check-equal? (map shown-time (first (days-of-agenda (entries "* a <2027-01-05 Tue 9:00>\nSCHEDULED: <2026-12-29 Tue>\n") today 1 today))) '(#f)))
(test-case "a month after the 31st is a day that is there"
  (check-equal? (map length (days-of-agenda (entries "* rent <2026-10-31 Sat +1m>\n") today 4 today)) '(0 0 1 0)))
(test-case "a search that cannot be read says why"
  (for ([words (in-list '("" "work|" "(what)" "A<\"<soon>\"" "A<{x}" "{[}"))]) (check-true (string? (read-match words today now)) words))
  (for ([words (in-list '("a+b" "+a|-b" "{^a}" "/!" "TODO" "x=1/A|B" "p=\"a|b/c\""))]) (check-true (procedure? (read-match words today now)) words)))
