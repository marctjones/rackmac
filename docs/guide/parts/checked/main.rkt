#lang rackmac/part
;; Joins the selected lines into one, and says what is expected of it.
(require rackmac/documents rackmac/shell rackmac/text racket/string)
(provide start)

(define (joined words)
  (string-join (map string-trim (string-split words "\n")) " "))

(define (start _grants)
  (register! 'command 'join-lines
             (make-command 'join-lines run #:title "Join Lines" #:help "Makes one line of the selected ones."
                           #:applies (lambda (context) (document? (context-value context)))
                           #:arguments (list (make-argument 'document document-handle-type))))
  ;; Tools > Check This Part runs these.
  (register! 'part-check "takes the spaces at the ends of lines away"
             (part-check (lambda ()
                           (expect (joined "one \n  two") "one two")
                           (expect (joined "") ""))))
  (register! 'part-check "changes only what is selected"
             (command-check 'join-lines "a\nb\nc" "a b\nc" #:select '(0 3))))

(define (run context document)
  (define now (call-service 'documents 'read document))
  (define content (snapshot-value now))
  (define place (or (context-selection context) (list 0 0)))
  (define words (substring (rope->string (document-text content)) (car place) (cadr place)))
  (define edits (list (list (car place) (cadr place) (joined words))))
  (call-service 'documents 'commit-one document (snapshot-version now) (text-change content edits) (hasheq 'label "Join Lines"))
  (void))
