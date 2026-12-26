#lang rackmac/part
;; Editing a text: commands on a document that they are handed, and nothing else.
(require rackmac/documents rackmac/text)
(provide start)

(define (start _grants)
  (register! 'command 'type-text
             (make-command 'type-text (lambda (_ctx d from to new) (replace d from to new (hasheq 'label "Typing" 'typing? #t)))
                           #:title "Type" #:help "Puts what was typed in place of a range of the text." #:arguments range-and-text))
  (register! 'command 'paste-text
             (make-command 'paste-text (lambda (_ctx d from to new) (replace d from to new (hasheq 'label "Paste")))
                           #:title "Paste Text" #:help "Puts a text in place of a range of the text." #:arguments range-and-text)))

(define range-and-text
  (list (make-argument 'document document-handle-type) (make-argument 'from number-type) (make-argument 'to number-type) (make-argument 'new string-type)))

(define (replace d from to new note)
  (define s (call-service 'documents 'read d))
  (unless (call-service 'documents 'commit-one d (snapshot-version s) (text-change (snapshot-value s) (list (list from to new))) note)
    (error "The document moved on while it was changed.")))
