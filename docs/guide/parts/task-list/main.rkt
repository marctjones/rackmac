#lang rackmac/part
;; A text format: files that end in .tasks. A line that ends with a colon is a heading, and a line that starts with
;; "[ ] " or "[x] " is a task. The headings show in the Outline panel, and Cmd+Shift+D (Ctrl+Shift+D) marks a task as done.
(require rackmac/documents rackmac/text rackmac/shell racket/string)
(provide start)

(define (start _grants)
  (register! 'document-kind 'task-list
             (make-text-kind 'task-list
                             #:doc "A list of tasks under headings."
                             #:files '("*.tasks")
                             #:examples '("Today:\n[ ] Call the printer\n[x] Send the invoice\n")))
  (define here (in-kind 'task-list))
  (register! 'text-outline 'task-list headings #:scope here)
  (register! 'command 'mark-task
             (make-command 'mark-task mark
                           #:title "Mark Task as Done"
                           #:help "Marks the task at the caret as done, or as not done."
                           #:arguments (list (make-argument 'document document-handle-type)))
             #:scope here)
  (register! 'key-binding (key-chord "Mod+Shift+D") (invocation-template 'mark-task '()) #:scope here))

;; Each heading with the place in the text where it starts.
(define (headings record)
  (define text (rope->string (document-text (document-record-value record))))
  (define-values (found _end)
    (for/fold ([found '()] [start 0]) ([line (in-list (string-split text "\n" #:trim? #f))])
      (define next (+ start (string-length line) 1))
      (if (and (string-suffix? line ":") (> (string-length line) 1))
          (values (cons (outline-entry 1 (substring line 0 (sub1 (string-length line))) start) found) next)
          (values found next))))
  (reverse found))

(define (mark context document)
  (define now (call-service 'documents 'read document))
  (define text (document-text (snapshot-value now)))
  (define caret (cadr (or (context-selection context) (list 0 0))))
  (define line (rope-offset->line text caret))
  (define start (rope-line->offset text line))
  (define words (rope-line-string text line))
  (define box (cond [(string-prefix? words "[ ] ") "[x]"] [(string-prefix? words "[x] ") "[ ]"] [else #f]))
  (when box
    (call-service 'documents 'commit-one document (snapshot-version now)
                  (text-change (snapshot-value now) (list (list start (+ start 3) box)))
                  (hasheq 'label "Mark Task")))
  (void))
