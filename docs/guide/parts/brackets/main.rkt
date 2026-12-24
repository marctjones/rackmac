#lang rackmac/part
;; Puts a word in brackets after what is selected. It asks for the word, and Cmd+Shift+B (Ctrl+Shift+B) runs it.
(require rackmac/documents rackmac/text)
(provide start)

(define (start _grants)
  (register! 'command 'add-in-brackets
             (make-command 'add-in-brackets run
                           #:title "Add in Brackets…"
                           #:help "Puts a word of yours in brackets after the selected words."
                           #:applies (lambda (context) (document? (context-value context)))
                           #:arguments (list (make-argument 'document document-handle-type)
                                             (make-argument 'word string-type #:prompt "What to put in brackets"))))
  (register! 'key-binding (key-chord "Mod+Shift+B") (invocation-template 'add-in-brackets '())))

(define (run context document word)
  (define now (call-service 'documents 'read document))
  (define place (or (context-selection context) (list 0 0)))
  (define end (cadr place))
  (define edits (list (list end end (string-append " (" word ")"))))
  (call-service 'documents 'commit-one document (snapshot-version now)
                (text-change (snapshot-value now) edits)
                (hasheq 'label "Add in Brackets"))
  (void))
