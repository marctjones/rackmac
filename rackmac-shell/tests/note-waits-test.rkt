#lang racket/base
;; Tasks that wait for others, and how a task's line is explained (rackmac #899, #772).
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-to selection-cursor)
         "../../rackmac-kernel/main.rkt" "../../rackmac-markdown/outline.rkt"
         "../date-words.rkt" "../entries.rkt" "../files.rkt" "../folders.rkt" "../note-links.rkt" "../note-tasks.rkt" "../note-waits.rkt" "../panel.rkt" "../task-explained.rkt" "../window.rkt" "../workspace.rkt")

(define now "2027-01-08")
(define (tasks text) (filter (lambda (t) (memq (item-line-kind (outline-item-item t) (outline-item-workflow t)) '(open in-progress))) (outline-tasks text)))
(define-values (lease trip) (values (string->path "/n/Lease.md") (string->path "/n/sub/Trip.md")))
(define (waits-of lease-text trip-text)
  (define all (list (cons lease (tasks lease-text)) (cons trip (tasks trip-text))))
  (define ask (waiting (make-note-index (list (list lease) (list trip))) all))
  (for*/list ([p (in-list all)] [t (in-list (cdr p))]) (ask (car p) t)))

(test-case "a task waits for one that is open: by id, by heading, in another note"
  (check-equal? (waits-of "- [ ] Draft ^draft\n- [ ] Send after ^draft\n" "- [ ] Pay after [[Lease#^draft]]\n") '(() ("Draft") ("Draft")))
  (check-equal? (waits-of "# Budget\n- [ ] Count\n# TODO Sign\n" "- [ ] Pay after [[Lease#Budget]] after [[Lease#sign]]\n") '(() () ("Budget" "Sign"))))
(test-case "one that is done, or not there, holds nobody up"
  (check-equal? (waits-of "- [x] Draft ^draft\n- [ ] Send after ^draft\n" "- [ ] Pay after [[Lease#Nothing]] after [[Gone#Budget]]\n") '(() ())))
(test-case "a task does not wait for itself"
  (check-equal? (waits-of "# Budget\n- [ ] Count after [[#Budget]]\n" "") '(())))

(define (first-task text) (first (outline-tasks text)))
(define (says text) (explained (first-task text) builtin-workflow now))
(test-case "a line in words"
  (check-equal? (says "# House #home\n- [ ] Call Bob due 2027-01-09 !high #phone\n")
                '("Task: Call Bob" "State: open" "Due: Tomorrow (2027-01-09)" "Priority: !high" "Tag: #phone" "From above it in the note: #home"))
  (check-not-false (member "The box and WAITING do not agree. The box counts."
                           (explained (first-task "---\nworkflow: TODO WAITING | DOING | DONE | CANCELLED\n---\n- [x] WAITING Reply\n") builtin-workflow now))))
(define (nearly text) (let ([at (near-miss (first-task text) now)]) (and at (substring text (car at) (cdr at)))))
(test-case "what is nearly a day or a priority"
  (check-equal? (nearly "- [ ] Send draft due 2027-01-08 to landlord\n") "due 2027-01-08")
  (check-equal? (nearly "- [ ] Send draft due friday\n") "due friday")
  (for ([fine (in-list '("- [ ] Send draft due 2027-01-08\n" "- [ ] Rent is due\n" "- [x] Old one\n" "- [ ] Start the car\n"))]) (check-false (nearly fine) fine)))

(start-shell!)
(void (open-shell!))
(test-case "the editor marks such a line, explains it, and puts it right"
  (define text "- [ ] Send draft due 2027-01-08 to landlord\n")
  (define view (open-file! (put! "Send.md" text)))
  (define (marks) (hash-ref (document-record-derived (view-record (current-workspace) view)) 'task-lines #f))
  (until "the mark" (lambda () (turns) (and (marks) (pair? (decoration-set->list (marks))))))
  (define d (first (decoration-set->list (marks))))
  (check-equal? (substring text (decoration-from d) (decoration-to d)) "due 2027-01-08")
  (update-view! view #:selection (selection-cursor 8)) (turns)
  (answering "OK" (run! view 'explain-task-line) (turns))
  (check-equal? asked '("How this line is read"))
  (check-equal? (text-in view) text)
  (answering "Fix Task Line" (run! view 'explain-task-line) (turns))
  (until "the line put right" (lambda () (turns) (equal? (text-in view) "- [ ] Send draft to landlord due 2027-01-08\n")))
  (close-all!))
