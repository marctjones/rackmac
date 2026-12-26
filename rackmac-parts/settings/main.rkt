#lang rackmac/part
;; The person's settings (docs/REDESIGN.md §3.12): a text document like any other, so that they are read, edited, searched and
;; undone as text. After each change the kernel is told the lines, and it decides which value holds where. A text that cannot be
;; read, as while someone is typing in it, changes nothing: the lines of before go on.
;;
;; The cell has 'document, the document's number, and 'lines, those in force; it is empty until the settings are opened.
(require racket/list rackmac/documents rackmac/text "lines.rkt")
(provide start)

(define (start _grants)
  (define cell
    (provide-service! 'settings
                      #:open (lambda (text) (open text)) #:text (lambda () (rope->string (document-text (snapshot-value (now)))))
                      #:set (lambda (name value scope) (change name scope (list value))) #:remove (lambda (name scope) (change name scope #f))
                      #:lines (lambda () (hash-ref (cell-ref cell) 'lines '())) #:problems (lambda () (problems))
                      #:hand (lambda (operations) (call-service 'documents 'hand (number) operations))
                      #:resume (lambda () (resume))))

  (define (number) (or (hash-ref (cell-ref cell) 'document #f) (error "The settings were not opened yet.")))
  (define (now) (call-service 'documents 'read (number)))
  (define (put! key value)
    (define old (cell-ref cell))
    (unless (or (equal? (hash-ref old key #f) value) (cell-swap! cell old (hash-set old key value))) (put! key value)))

  ;; text: as it was saved, or #f for none. What was open is closed.
  (define (open text)
    (define before (hash-ref (cell-ref cell) 'document #f))
    (define n (call-service 'documents 'open 'text (make-document (string->rope (or text no-settings)))))
    (put! 'document n)
    (when before (call-service 'documents 'close before))
    (resume))

  ;; What was set may have moved on while another provider was here, or gone back.
  (define (resume)
    (define n (hash-ref (cell-ref cell) 'document #f))
    (when n
      (listen n)
      (take-lines (document-text (snapshot-value (now))))))

  (define (take-lines rope)
    (define lines (text->lines (rope->string rope)))
    (unless (string? lines) (put! 'lines lines))
    (tell-settings! (hash-ref (cell-ref cell) 'lines '()))
    (void))
  (define (problems)
    (define lines (text->lines (rope->string (document-text (snapshot-value (now))))))
    (if (string? lines) (list lines) (tell-settings! lines)))

  (define (change name scope value)
    (check-protected name)
    (define s (now))
    (define d (snapshot-value s))
    (define edit (line-edit (rope->string (document-text d)) name scope value))
    (when edit
      (unless (call-service 'documents 'commit-one (number) (snapshot-version s) (text-change d (list edit)) (hasheq 'label "Change Setting"))
        (error "The settings moved on while they were changed."))
      (void)))

  ;; Only this document's changes are of interest.
  (define (listen n)
    (register! 'change-filter 'settings guard #:scope (in-document n))
    (register! 'change-listener 'settings (lambda (c) (when (commit-after c) (take-lines (document-text (commit-after c))))) #:scope (in-document n)))

  ;; A part that may change documents may change this one, but not what only the person may set.
  (define (guard e value)
    (define-values (after _inverse) (change-apply (edit-change e) value))
    (define lines (text->lines (rope->string (document-text after))))
    (and (or (memq (first (call-origin)) '(kernel settings history))
             (string? lines)
             (equal? (protected-lines lines) (protected-lines (hash-ref (cell-ref cell) 'lines '()))))
         (edit-change e)))
  (define (check-protected name)
    (unless (or (null? (protected-lines (list (list name #f #f)))) (caller-holds? '(full)))
      (raise-arguments-error 'settings "only the person can change this setting" "setting" name)))
  (void))
