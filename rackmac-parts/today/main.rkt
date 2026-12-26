#lang rackmac/part
;; The open tasks of all notes by when they are due, for the panel Today. A part in its place can arrange them otherwise, such as by note. It is given an
;; open-task for each, and a row's value is its number. A task that starts on a later day is left out until then. One that waits for another stands by itself,
;; unless it is due: then it is with what is due, and says what it waits for.
(require rackmac/shell racket/list racket/string)
(provide start)

(define (start _grants) (provide-service! 'today by-day))

(define (by-day tasks)
  (define numbered (for/list ([t (in-list tasks)] [n (in-naturals)] #:unless (and (open-task-starts t) (positive? (open-task-starts t)))) (cons n t)))
  (for*/list ([g (in-list groups)] [its (in-value (filter (lambda (p) (equal? (group-of (cdr p)) g)) numbered))] #:when (pair? its))
    (panel-item g (list (format "~a (~a)" g (length its)) "") #f (map row (sort its sooner?)) (not (member g '("Later" "Waiting"))))))

(define groups '("Overdue" "Today" "Next 7 Days" "Coming Up" "Later" "No Date" "Waiting"))
(define (group-of t)
  (define due (open-task-days t))
  (cond [(and (pair? (open-task-waits t)) (or (not due) (positive? due))) "Waiting"]
        [(not due) "No Date"] [(negative? due) "Overdue"] [(zero? due) "Today"] [(<= due 7) "Next 7 Days"]
        [(and (open-task-warn t) (<= due (open-task-warn t))) "Coming Up"]
        [else "Later"]))

;; By day, then what matters most, and then as they are in the notes.
(define priorities '(highest high medium low lowest))
(define (rank t) (or (index-of priorities (open-task-priority t)) (length priorities)))
(define (sooner? a b)
  (define-values (day-a day-b) (values (or (open-task-days (cdr a)) 0) (or (open-task-days (cdr b)) 0)))
  (define-values (rank-a rank-b) (values (rank (cdr a)) (rank (cdr b))))
  (cond [(not (= day-a day-b)) (< day-a day-b)] [(not (= rank-a rank-b)) (< rank-a rank-b)] [else (< (car a) (car b))]))

;; The key has the note and the words, so that a task stays the same row when lines are typed above it.
(define (row p)
  (define t (cdr p))
  (panel-item (list (open-task-note t) (open-task-text t))
              (list (string-append (if (eq? (open-task-state t) 'in-progress) "\u25B8 " "") (open-task-text t) "  \u2013 " (open-task-note t) (if (pair? (open-task-waits t)) (string-append ", after " (string-join (open-task-waits t) ", ")) "")) (or (open-task-due t) ""))
              (car p) '() #f))
