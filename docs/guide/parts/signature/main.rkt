#lang rackmac/part
;; Puts the text of ~/Documents/signature.txt where the caret is. The file is the only one this part can read.
(require rackmac/documents rackmac/text)
(provide start)

(define (start grants)
  (define signature-file (hash-ref grants '(file "~/Documents/signature.txt" read)))
  (define (run context document)
    (define signature (bytes->string/utf-8 (file-read signature-file)))
    (define now (call-service 'documents 'read document))
    (define place (or (context-selection context) (list 0 0)))
    (call-service 'documents 'commit-one document (snapshot-version now)
                  (text-change (snapshot-value now) (list (list (car place) (cadr place) signature)))
                  (hasheq 'label "Insert Signature"))
    (void))
  (register! 'command 'insert-signature
             (make-command 'insert-signature run
                           #:title "Insert Signature"
                           #:help "Puts your signature where the caret is."
                           #:applies (lambda (context) (document? (context-value context)))
                           #:arguments (list (make-argument 'document document-handle-type)))))
