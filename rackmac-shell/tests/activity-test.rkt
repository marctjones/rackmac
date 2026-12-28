#lang racket/base
;; The Activity Log (rackmac #966): what was told and what went wrong in a part, newest first, and what can be done from there.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/test.rkt" accessibility-node-name click! find find-all handle-node)
         "../../rackmac-kernel/main.rkt" "../activity.rkt" "../files.rkt" "../panel.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define (rows) (for/list ([v (present-parts ((panel-content (panel-named 'activity)) (make-context (current-workspace) #:source 'menu)))]) v))
;; Without the time.
(define (says) (for/list ([r (in-list (rows))]) (take (present-cells r) 3)))
(define (tell! words level) (change-workspace! (message-change (make-message words #:level level))) (turns))
(define (details-of row answer)
  (answering answer (check-equal? (run! #f 'activity-details row) 'done) (until "the question" (lambda () (pair? asked)))))

(define broken
  (load-approved!
   (part-folder 'broken '()
                '(provide start)
                '(define (start grants) (register! 'command 'break-it (make-command 'break-it (lambda (context) (error "It is broken.")) #:title "Break" #:help "Fails."))))))

(test-case "the newest is first, with its time and kind"
  (run! #f 'clear-activity)
  (turns)
  (tell! "It was saved." 'info)
  (tell! "It was\nnot saved." 'warning)
  (check-equal? (says) '(("It was not saved." "Rackmac" "Warning") ("It was saved." "Rackmac" "Note")))
  (check-regexp-match #px"^\\d\\d:\\d\\d$" (last (present-cells (first (rows)))))
  (check-regexp-match #rx"\tWarning\tRackmac\tIt was\nnot saved.$" (present-text (first (rows)))))

(test-case "a part's command that fails is one row with the part's name, and the same again is counted"
  (run! #f 'clear-activity)
  (turns)
  (for ([i 3]) (run-from-window! #f 'break-it) (turns))
  (check-equal? (says) '(("It is broken. (3 times)" "broken" "Error")))
  (tell! "Something else." 'info)
  (run-from-window! #f 'break-it)
  (turns)
  (check-equal? (length (rows)) 3))

(test-case "the panel shows the rows, and Find leaves those of one part"
  (define view (open-file! (put! "a.txt" "text")))
  (run-from-window! view 'show-panel 'activity)
  (until "the rows" (lambda () (pair? (find-all shell #:name "Something else."))))
  (check-true (pair? (find-all shell #:name "It is broken."))))

(test-case "its details lead to the line, in the part's own file"
  (define row (first (rows)))
  (details-of row "Go to Line 3")
  (define (its-view) (findf (lambda (v) (regexp-match? #rx"break-it" (text-in v))) (open-views)))
  (until "the program at the line" (lambda () (and (its-view) (= 3 (line-in (its-view)))))))

(test-case "its details offer to turn the part off"
  (define row (first (rows)))
  (details-of row "OK")
  (check-equal? (length asked) 1)
  (check-regexp-match #rx"Error in .broken. at" (first asked))
  (check-true (and (registry-lookup 'command 'break-it) #t))
  (details-of row "Turn Off Part")
  (until "it to be off" (lambda () (not (registry-lookup 'command 'break-it))))
  (check-true (part-off? 'broken)))

(test-case "it can be emptied, and what was told before does not come back"
  (run! #f 'clear-activity)
  (turns)
  (tell! "A new one." 'info)
  (check-equal? (says) '(("A new one." "Rackmac" "Note"))))
(close-all!)

(test-case "what a part says of a copy that it opens has the part's name"
  (load-approved!
   (part-folder 'sender '((needs (call (command open-copy)))) '(require rackmac/shell) '(provide start)
                '(define (start grants)
                   (register! 'command 'send-it
                              (make-command 'send-it (lambda (ctx) (void (run-named-command 'open-copy ctx "note.txt" #"Hello" #f "It is safe."))) #:title "Send" #:help "Sends.")))))
  (run! #f 'send-it)
  (void (until "the message" (lambda () (member "The part \u201Csender\u201D says: It is safe." (messages))))))
