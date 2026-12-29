#lang rackmac/part
;; The open tasks of a file for Rackmac's panel Today, and what becomes of one there. A task is a heading with a state that means open. One in an archived tree or under a
;; heading that is commented out is left out, as Org's agenda does.
(require racket/list racket/string rackmac/shell "parser.rkt" "edits.rkt" "dates.rkt" "links.rkt" "clocks.rkt")
(provide tasks-in task-change task-added dates-in)

(define usual-warning 14)              ; days before a deadline, when it does not say how many

(define (tasks-in d)                   ; -> text-tasks
  (define open-words (append* (map car (settings-states (org-text-settings d)))))
  (filter values (of-shown (each-heading d (lambda (h s place) (read-task h s place open-words))))))
;; all: for each heading (list level hidden? what); -> what of those that count.
(define (of-shown all)
  (define-values (shown _hidden)
    (for/fold ([shown '()] [hidden #f]) ([t (in-list all)])      ; hidden: the level of the heading that hides what is under it
      (define level (first t))
      (cond [(and hidden (> level hidden)) (values shown hidden)]
            [(second t) (values shown level)]
            [else (values (cons (third t) shown) #f)])))
  (reverse shown))
(define (hides? s h)          ; what was archived under a heading of the same file too
  (define-values (_level _word _priority tags comment?) (apply values (node-facts h))) (or comment? (commented? s h) (and (member "ARCHIVE" tags) #t) (and (property s h "ARCHIVE_TIME") #t)))
(define (read-task h s place open-words)
  (define-values (level word priority _tags _comment?) (apply values (node-facts h)))
  (define task
    (and word (member word open-words)
         (let ([deadline (planned s h "DEADLINE")] [scheduled (planned s h "SCHEDULED")])
           (text-task place (title-of s h) (or (and deadline (car deadline)) (and scheduled (car scheduled)))
                      (and deadline scheduled (car scheduled))
                      (and deadline (or (days-of (cdr deadline)) usual-warning))
                      (priority-of priority) (if (member word in-progress) 'in-progress 'open)))))
  (list level (hides? s h) task))

;; What has a day, for reminders and calendar files: deadlines, scheduled days and other dates in <>, of headings that are not done. A date in [] means nothing for the agenda, in Org too.
(define (dates-in d)                   ; -> text-dates
  (define done-words (settings-done (org-text-settings d)))
  (append* (of-shown (for/list ([p (in-list (whole-headings d))]) (read-dates (first p) (second p) (third p) done-words)))))
(define (read-dates h s place done-words)
  (define word (second (node-facts h)))
  (define warning (let ([m (regexp-match #px"^\\d{1,5}$" (or (property s h "APPT_WARNTIME") ""))]) (and m (string->number (first m)))))     ; minutes, as in Emacs
  (define dates
    (if (member word done-words)
        '()
        (for/list ([its (in-list (stamps-of s h))])
          (define-values (kind day time more) (apply values its))
          (define-values (from to) (minutes-of time))
          (define task? (and word kind #t))
          (text-date place (title-of s h) (if (equal? kind "DEADLINE") 'due 'on) task? day from to (repeat-of more task?)
                     (or warning (let ([m (regexp-match #px"(?:^|[ ])--?(\\d{1,3})h" more)]) (and m (* 60 (string->number (second m))))))))))
  (list (first (node-facts h)) (hides? s h) dates))
(define (minutes-of time)              ; "14:00-16:00" -> 840 and 960
  (define all (map (lambda (m) (+ (* 60 (string->number (first m))) (string->number (second m)))) (regexp-match* #px"(\\d+):(\\d\\d)" (or time "") #:match-select rest)))
  (define (nth k) (and (> (length all) k) (< (list-ref all k) 1440) (list-ref all k)))
  (values (nth 0) (nth 1)))
;; One that counts from the day a task is done has no next day yet. Every so many hours is no repeat of days.
(define (repeat-of more task?)
  (define m (regexp-match #px"(?:^|[ ])([.+]?)[+]([1-9]\\d{0,3})([dwmy])" more))
  (and m (not (and task? (string=? (second m) ".")))
       (list (string->number (third m)) (case (fourth m) [("d") 'day] [("w") 'week] [("m") 'month] [else 'year]))))

;; Org has one word or more for what is open, and nothing says which mean that somebody is at it. These are what people use.
(define in-progress '("DOING" "STARTED" "INPROGRESS" "IN-PROGRESS" "IN_PROGRESS"))
(define cancelled '("CANCELLED" "CANCELED" "KILLED"))
(define (priority-of p)                ; a letter's or a number's place among the priorities
  (cond [(not p) #f] [else (case (integer->char p) [(#\A #\a) 'high] [(#\B #\b) 'medium] [(#\C #\c) 'low] [else (if (>= p 65) 'lowest #f)])]))
(define (days-of more)                 ; " +1w -3d" -> 3
  (define m (regexp-match #px"(?:^|[ ])--?(\\d+)([dwmy])" more))
  (and m (* (string->number (second m)) (case (third m) [("d") 1] [("w") 7] [("m") 30] [else 365]))))

;; A new task at the end of the file, as a heading of the first level. -> changes
(define (task-added d task)
  (define s (org-text-text d))
  (define newline (newline-at s 0))
  (define word (or (for/first ([q (in-list (settings-states (org-text-settings d)))] #:when (pair? (first q))) (first (first q))) "TODO"))
  (define end (string-length s))
  (list (list end end (string-append (if (or (= end 0) (char=? (string-ref s (sub1 end)) #\newline)) "" newline)
                                     "* " word " " (text-task-title task) newline
                                     (if (text-task-due task) (string-append "DEADLINE: " (stamp-of (text-task-due task)) newline) "")))))

;; what: done, in-progress, cancelled or (list 'due day-or-#f). -> changes, or a text that says why not.
(define (task-change d place what today now)
  (define words (settings-states (org-text-settings d)))
  (define word (state-at d place))
  (define its (or (findf (lambda (q) (member word (append* q))) words) (first words)))       ; the states that go with the one it has
  (define (change-to word none) (if word (state-changed d place word today now) none))
  (cond
    [(pair? what)
     (define scheduled-only? (and (planned-at d place "SCHEDULED") (not (planned-at d place "DEADLINE"))))
     (set-planning d place (if scheduled-only? "SCHEDULED" "DEADLINE") (second what))]
    [(eq? what 'done) (change-to (findf (lambda (w) (not (member w cancelled))) (second its)) "This file has no state that means done.")]
    [(eq? what 'cancelled) (change-to (findf (lambda (w) (member w cancelled)) (second its)) "This file has no state that means cancelled, such as CANCELLED.")]
    [else (change-to (findf (lambda (w) (member w in-progress)) (first its)) "This file has no state that means in progress, such as STARTED.")]))
