#lang racket/base
;; Notes as what views ask about (rackmac-notes/records.rkt).
(require rackunit racket/file racket/list racket/runtime-path racket/string "../../rackmac-markdown/outline.rkt" "../records.rkt" "../view-query.rkt")
(define text "---\ntype: Project\ntags: [home]\nbudget: 1200\nstart: 2027-01-01\n---\n# Kitchen @Ann\n- [ ] Measure due 2027-01-05 estimate 1h30m !high ^measure\n- [ ] Paint after ^measure {colour=blue}\n## Walls\n- [x] Clean done 2027-01-02\n# Garden\n- [/] Dig @Jane #out\n")
(define all (note-records (note-read text) #:title "House" #:folder "Plans" #:modified "2027-01-07" #:today "2027-01-08"
                          #:waits (lambda (i) (if (regexp-match? #rx"Paint" (format "~s" i)) '("Measure") '())) #:source values))
(define (ask q) (for*/list ([g (in-list (answer-groups (ask-view q all #:today "2027-01-08" #:me "Jane" #:this "House")))] [r (in-list (group-rows g))]) (map value-words (row-cells r))))
(test-case "tasks"
  (check-equal? (ask "tasks sort by title show as list with title, state, heading, tag, person")
                '(("Clean" "done" "Walls" "home" "Ann") ("Dig" "in progress" "Garden" "out, home" "Jane") ("Measure" "open" "Kitchen" "home" "Ann") ("Paint" "open" "Kitchen" "home" "Ann")))
  (check-equal? (ask "tasks where overdue show as list with title, due, estimate, priority, id") '(("Measure" "2027-01-05" "1.5" "high" "measure")))
  (check-equal? (ask "tasks where blocked show as list with title, waits for, colour") '(("Paint" "Measure" "blue")))
  (check-equal? (ask "tasks where ready show as list with title") '(("Measure") ("Dig")))
  (check-equal? (ask "tasks where person is me show as list with title") '(("Dig")))
  (check-equal? (ask "tasks where closed show as list with closed") '(("2027-01-02")))
  (check-equal? (length (ask "tasks where note.type is Project and note.budget > 1000 and #home")) 4))
(test-case "notes and sections"
  (check-equal? (ask "notes where type is Project show as list with title, open tasks, done tasks, overdue tasks, estimate, start, modified") '(("House" "3" "1" "1" "1.5" "2027-01-01" "2027-01-07")))
  (check-equal? (ask "sections sort by title show as list with title, open tasks, level") '(("Garden" "1" "1") ("Kitchen" "2" "1") ("Walls" "0" "2"))))

;; The numbered examples of docs/OUTLINE-FORMAT.md that are of views: a note, a view of it, and the table that it shows.
(define-runtime-path spec "../../docs/OUTLINE-FORMAT.md")
(define (cells table) (for/list ([line (in-list (string-split table "\n"))]) (map string-trim (string-split (string-trim (string-trim line) "|") "|" #:trim? #f))))
(test-case "the examples of the format's document"
  (define examples (regexp-match* #px"````view-example (\\d+)\n(.*?)\n```view\n(.*?)\n```\n=>\n(.*?)\n````" (file->string spec) #:match-select cdr))
  (check-equal? (map (lambda (e) (string->number (first e))) examples) '(36 37 38))
  (for ([e (in-list examples)])
    ;; ^tiles is a task that is not done: what waits for it is told by hand here, as the shell finds it in the index of all notes
    (define records (note-records (note-read (second e)) #:title "Example" #:folder "Notes" #:modified #f #:today "2027-01-01"
                                  #:waits (lambda (i) (if (regexp-match? #rx"after " (item-line->string (outline-item-item i))) '("Order tiles") '())) #:source values))
    (define a (ask-view (third e) records #:today "2027-01-01" #:me "" #:this "Example"))
    (define rows (for*/list ([g (in-list (answer-groups a))] [r (in-list (group-rows g))]) (map value-words (row-cells r))))
    (define totals (if (answer-totals a) (list (cons "Total" (map (lambda (t) (if t (value-words t) "")) (rest (answer-totals a))))) '()))
    (define wanted (cells (fourth e)))
    (check-equal? (map string-downcase (first wanted)) (answer-columns a) (first e))
    (check-equal? (append rows totals) (cddr wanted) (first e))))

