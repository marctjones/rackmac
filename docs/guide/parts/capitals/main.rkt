#lang rackmac/part
;; Your command. Change it, then choose Tools > Load This Part: the new version takes the place of this one at once.
(require rackmac/documents rackmac/text)
(provide start)

;; What is put in place of the words that are selected.
(define (change words)
  (if (string=? words "") "Hello!" (string-upcase words)))

(define (start _grants)
  (register! 'command 'capitals
             (make-command 'capitals run #:title "Capitals" #:help "Puts the selected words in capitals."
                           #:applies (lambda (context) (document? (context-value context)))
                           #:arguments (list (make-argument 'document document-handle-type)))))

;; Runs when you choose the command, with the document that you are in.
(define (run context document)
  (define now (call-service 'documents 'read document))
  (define content (snapshot-value now))
  (define place (or (context-selection context) (list 0 0)))
  (define words (substring (rope->string (document-text content)) (car place) (cadr place)))
  (define edits (list (list (car place) (cadr place) (change words))))
  (call-service 'documents 'commit-one document (snapshot-version now) (text-change content edits) (hasheq 'label "Capitals"))
  (void))
