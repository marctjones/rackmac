#lang rackmac/part
;; Pastes what was copied as a Markdown quotation, with "> " before each line.
;; The clipboard can be slow, so it is read by work of the part's own, and a second command puts the text in.
(require rackmac/documents rackmac/text racket/string)
(provide start)

(define (in-a-text? context) (document? (context-value context)))

(define (start grants)
  (define clipboard (hash-ref grants '(clipboard-read)))
  ;; Runs when you choose the command. It starts the work and is done at once.
  (define (paste context document)
    (start-work
     (lambda ()
       (define copied (clipboard-text clipboard))
       (when copied (ask-for-command 'insert-quotation context document (quoted copied)))))
    (void))
  (register! 'command 'insert-quotation
             (make-command 'insert-quotation insert
                           #:title "Insert Quotation…"
                           #:help "Puts text in the document as it is given."
                           #:applies in-a-text?
                           #:arguments (list (make-argument 'document document-handle-type)
                                             (make-argument 'text string-type #:prompt "The text"))))
  (register! 'command 'paste-as-quotation
             (make-command 'paste-as-quotation paste
                           #:title "Paste as Quotation"
                           #:help "Pastes what you copied as a quotation."
                           #:applies in-a-text?
                           #:arguments (list (make-argument 'document document-handle-type)))))

(define (quoted text)
  (string-join (for/list ([line (in-list (string-split text "\n" #:trim? #f))]) (string-append "> " line)) "\n"))

;; The document may have changed since the command was chosen, so it is read again here.
(define (insert context document text)
  (define now (call-service 'documents 'read document))
  (define content (snapshot-value now))
  (define end (rope-length (document-text content)))
  (define place (or (context-selection context) (list 0 0)))
  (define edits (list (list (min end (car place)) (min end (cadr place)) text)))
  (call-service 'documents 'commit-one document (snapshot-version now) (text-change content edits)
                (hasheq 'label "Paste as Quotation"))
  (void))
