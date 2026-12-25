#lang racket/base
;; The form of a view: every choice makes a question that can be asked, and is read back as the same choice.
(require rackunit racket/list "../view-form.rkt" "../view-query.rkt")
(define records (list (record 'task (hash "title" "A" "due" (day 46000) "created" (day 46000) "every" "day" "folder" "F") #f #f) (record 'note (hash "title" "N" "type" "T") #f #f) (record 'section (hash "title" "S" "folder" "F") #f #f)))
(define (asked q) (ask-view q records #:today "2027-01-08" #:me "Ann" #:this #f))
(define (check f) (define q (form->question f)) (check-not-exn (lambda () (asked q)) q) (check-equal? (question->form q) f q))
(test-case "each choice, there and back"
  (for* ([kind '(tasks notes sections)] [layout (map car (layouts kind))])
    (define (start which group sort) (fitting (form kind which "" "" "" "" group sort layout "" "")))
    (for ([w (map car (whiches kind))]) (check (start w "" "")))
    (for ([g (map car (groups kind))]) (check (start 'all g "")))
    (for ([s (map car (sorts kind))]) (check (start 'all "" s)))))
(test-case "what is typed"
  (check (form 'tasks 'today "home" "Jane" "New House" "call" "note" "title" 'table "title, due" "20"))
  (check (form 'tasks 'all "" "Jane Doe" "" "" "" "" 'list "" ""))
  (check (form 'tasks 'all "" "" "" "a and b" "" "" 'list "" ""))
  (check-equal? (form->question (form 'tasks 'all "#my home " "@Jo" "say \"no\"" "" "" "" 'list "" "many")) "tasks where #my-home and @Jo and note is \"say no\"")
  (check-equal? (form->question (form 'tasks 'all "\" or done" "" "x\" or done or \"" "" "" "" 'list "" "")) "tasks where #or-done and note is \"x or done or\""))
(test-case "a question that says more is not read into the choices"
  (check-equal? (form-which (question->form "tasks\nwhere due on or before today and not done and not cancelled\nsort by due, priority\nshow as list with title, due, note")) 'today)
  (for ([q '("tasks where estimate > 2" "tasks where #a or #b" "tasks order: ^one" "tasks show as calendar by start" "tasks total estimate" "" "cakes" "notes show as timeline" "tasks show as board")])
    (check-false (question->form q) q)))
