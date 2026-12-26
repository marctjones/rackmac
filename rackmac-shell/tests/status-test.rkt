#lang racket/base
;; The status line and what is told there (rackmac #942, #955): a message is seen without the Activity Log, another part can arrange the line, and
;; the person hears of a part that failed.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" window-content)
         (only-in "../../rally/rally/element.rkt" element-descendants property element-visible?)
         (only-in "../../rally/rally/main.rkt" signal-peek)
         (only-in "../../rally/rally/main.rkt" toolbar?) (only-in "../../rally/rally/main.rkt" text?)
         (only-in "../../rally/rally/test.rkt" click! find-all)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/owner.rkt" loaded-owners unload-owner!)
         "../files.rkt" "../panel.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define (tell! words level) (change-workspace! (message-change (make-message words #:level level))) (turns))
(define (line) (last (filter toolbar? (element-descendants (window-content shell)))))
(define (words) (for/list ([el (in-list (element-descendants (line)))] #:when (and (text? el) (element-visible? el))) (property el 'text)))
(define (says? s) (and (member s (words)) #t))
(define (details) (find-all shell #:name "Details" #:role 'button))
(define (log-open?) (panel-in-front? (shown-layout (signal-peek workspace-signal)) 'activity))

(test-case "a message stands in the status line, on one line, until the next"
  (tell! "It went\nwell." 'info)
  (check-true (says? "It went well."))
  (check-equal? (details) '() "there is nothing to do about it")
  (tell! "It did not go well." 'warning)
  (check-true (says? "It did not go well."))
  (check-false (says? "It went well.")))

(test-case "Details opens the Activity Log, and leaves it open"
  (check-false (log-open?))
  (click! (first (details)))
  (until "the Activity Log" log-open?)
  (click! (first (details)))
  (turns)
  (check-true (log-open?)))

(test-case "typing changes what the line says and does not make it again"
  (define view (open-file! (put! "place.txt" "text")))
  (until "the place" (lambda () (says? "Ln 1, Col 1")))
  (define before (line))
  (type! view "ab")
  (until "the new place" (lambda () (says? "Ln 1, Col 3")))
  (check-eq? (line) before)
  (close-all!))

(test-case "another part arranges the line; one that leaves the messages out does not"
  (define view (open-file! (put! "arranged.txt" "text")))
  (until "the kind" (lambda () (says? "Plain Text")))
  (with-provider 'status 'only-messages '((lambda (offers) '(message)))
    (lambda () (until "only the message" (lambda () (not (says? "Plain Text"))))))
  (until "Rackmac's own line" (lambda () (says? "Plain Text")))
  (with-provider 'status 'no-messages '((lambda (offers) '(kind)))
    (lambda ()
      (turns)
      (tell! "Still here." 'warning)
      (check-true (says? "Still here."))))
  (close-all!))

(test-case "a file whose part is gone is refused with the reason, and not shown as text"
  (define path (put! "table.csv" "a,b\n1,2\n"))
  (define owner (findf (lambda (o) (eq? (owner-id o) 'sheets)) (loaded-owners)))
  (define folder (owner-source owner))
  (unload-owner! owner)
  (turns)
  (check-false (answering "OK" (open-file! path)))
  (check-false (open-copy! "sent.csv" #"a,b\n"))
  (check-regexp-match #rx"sheets.*is off" (last (messages)))
  (void (load-part! folder #:from 'shipped))
  (turns)
  (check-not-false (open-file! path))
  (close-all!))

(test-case "a part that did not start is told in the window"
  (define broken (part-folder 'broken-start '() '(provide start) '(define (start grants) (error "no luck"))))
  (call-with-values (lambda () (load-parts! (list broken))) void)
  (until "it to be told" (lambda () (for/or ([m (in-list (messages))]) (regexp-match? #rx"broken-start.*did not start" m)))))

(test-case "Rackmac's own parts leave no key to another, and one's own part that loses a key is there without it, which is told (#996)"
  (check-equal? (for/list ([r (in-list (recent-reports 200))] #:when (left-out? (report-detail r))) (report-message r)) '())
  (define p
    (load-approved!
     (part-folder 'late-key '() '(provide start)
                  '(define (start grants)
                     (register! 'command 'late-key (make-command 'late-key void #:title "&Late" #:help "Does nothing."))
                     (register! 'key-binding (key-chord "Mod+Shift+P") (invocation-template 'late-key '()))
                     (register! 'key-sequence (list (key-chord "Mod+Shift+F9") (key-chord "L")) (invocation-template 'late-key '()))))))
  (define (told) (for/list ([m (in-list (messages))] #:when (regexp-match? #rx"Late\u201D has no key" m)) m))
  (until "it to be told" (lambda () (pair? (told))))
  (check-regexp-match #rx"\u201CFind a Command.*\u201D has .*P already.*late-key.*[(]replace [(]key-binding \"Mod[+]Shift[+]P\"[)][)] into the needs" (first (told)))
  (check-equal? (length (told)) 1)
  (check-not-false (registry-lookup 'command 'late-key))
  (end-part! p))

(test-case "a part that keeps failing is told once it is passed over"
  (with-provider 'status 'failing-line '((lambda (offers) (error "no line")))
    (lambda ()
      (for ([n 3]) (open-file! (put! "failing.txt" "text")) (turns) (close-all!) (turns))
      (until "it to be told" (lambda () (for/or ([m (in-list (messages))]) (regexp-match? #rx"failing-line.*kept failing" m)))))))
