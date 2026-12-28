#lang racket/base
;; Follow the Next Command (rackmac #686), with a part that is slow in one function.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         "../../rackmac-kernel/main.rkt" "../entries.rkt" "../files.rkt" "../follow-command.rkt" "../panel.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(void (open-shell!))
(turns)
(define at
  (part-folder 'slow-part '((needs)) '(provide start)
               '(define (count-slowly n) (let loop ([i 0]) (if (< i n) (loop (add1 i)) i)))
               '(define (start grants)
                  (register! 'command 'count-slowly (make-command 'count-slowly (lambda (_) (count-slowly 60000000) (void)) #:title "Count Slowly" #:help "Counts.")))))
(load-approved! at)
(define note (open-file! (put! "note.txt" "one")))

(define (rows) ((panel-content (panel-named 'followed-command)) (make-context (current-workspace))))
(define (title i) (car (panel-item-cells i)))

(test-case "nothing is listed before"
  (check-false (followed-command))
  (check-equal? (rows) '()))

(test-case "the next command is followed: what it called, and the function of the part in which the time went"
  (check-equal? (run! note 'follow-next-command) 'done)
  (check-equal? (run! note 'count-slowly) 'done)
  (until "the trace" followed-command)
  (check-equal? (trace-command (followed-command)) 'count-slowly)
  (define all (rows))
  (check-equal? (title (first all)) "Count Slowly")
  (check-not-false (findf (lambda (i) (equal? (cadr (panel-item-cells i)) "slow-part")) (panel-item-children (first all))) (format "~s" (map panel-item-cells (panel-item-children (first all)))))
  (define functions (panel-item-children (second all)))
  (define its (findf (lambda (i) (regexp-match? #rx"main[.]rkt line" (title i))) functions))
  (check-not-false its (format "~s" (map panel-item-cells functions)))
  (until "the panel" (lambda () (panel-in-front? (shown-layout (current-workspace)) 'followed-command)))
  (check-equal? (run! #f 'open-followed-function (panel-item-value its)) 'done)
  (turns)
  (check-true (regexp-match? #rx"count-slowly" (text-in (active-view (current-workspace))))))

(test-case "only one command is followed"
  (define before (followed-command))
  (run! note 'count-slowly)
  (turns)
  (check-eq? (followed-command) before))
(close-all!)
