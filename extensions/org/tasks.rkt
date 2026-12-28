#lang rackmac/part
;; The open tasks of a file for Rackmac's panel Today, and what becomes of one there. A task is a heading with a state that means open. One in an archived tree or under a
;; heading that is commented out is left out, as Org's agenda does.
(require racket/list racket/string rackmac/shell "parser.rkt" "edits.rkt" "dates.rkt" "links.rkt")
(provide tasks-in task-change task-added)

(define usual-warning 14)              ; days before a deadline, when it does not say how many

(define (tasks-in d)                   ; -> text-tasks
  (define open-words (append* (map car (settings-states (org-text-settings d)))))
  (define-values (tasks _hidden)
    (for/fold ([tasks '()] [hidden #f]) ([t (in-list (each-heading d (lambda (h s place) (read-task h s place open-words))))])      ; hidden: the level of the heading that hides what is under it
      (define level (first t))
      (cond [(and hidden (> level hidden)) (values tasks hidden)]
            [(second t) (values tasks level)]
            [else (values (if (third t) (cons (third t) tasks) tasks) #f)])))
  (reverse tasks))
(define (read-task h s place open-words)
  (define-values (level word priority tags comment?) (apply values (node-facts h)))
  (define task
    (and word (member word open-words)
         (let ([deadline (planned s h "DEADLINE")] [scheduled (planned s h "SCHEDULED")])
           (text-task place (title-of s h) (or (and deadline (car deadline)) (and scheduled (car scheduled)))
                      (and deadline scheduled (car scheduled))
                      (and deadline (or (days-of (cdr deadline)) usual-warning))
                      (priority-of priority) (if (member word in-progress) 'in-progress 'open)))))
  (list level (or comment? (and (member "ARCHIVE" tags) #t)) task))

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
  (define (change-to word none) (if word (change-state d place word today now) none))
  (cond
    [(pair? what)
     (define scheduled-only? (and (planned-at d place "SCHEDULED") (not (planned-at d place "DEADLINE"))))
     (set-planning d place (if scheduled-only? "SCHEDULED" "DEADLINE") (second what))]
    [(eq? what 'done) (change-to (findf (lambda (w) (not (member w cancelled))) (second its)) "This file has no state that means done.")]
    [(eq? what 'cancelled) (change-to (findf (lambda (w) (member w cancelled)) (second its)) "This file has no state that means cancelled, such as CANCELLED.")]
    [else (change-to (findf (lambda (w) (member w in-progress)) (first its)) "This file has no state that means in progress, such as STARTED.")]))
