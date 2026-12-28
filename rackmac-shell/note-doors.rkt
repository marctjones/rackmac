#lang racket/base
;; What the Markdown part has the window do, since it needs the files of the person's notes, which a part has no way to: commands that a part is given to call.
(require racket/list
         (only-in "../rally/rally/main.rkt" call-soon)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write! folder-file)
         "../rackmac-notes/view-query.rkt" "../rackmac-notes/view-table.rkt"
         "file-names.rkt" "files.rkt" "folders.rkt" "note-views.rkt" "workspace.rkt")
(provide put-answer open-or-make-note)

;; question: that of a view. from, to: what the table takes the place of. break: the text's line break; after: what follows the table.
(define-command (put-answer [question value-type] [from value-type] [to value-type] [break value-type] [after value-type])
  #:title "Put an Answer in the Note" #:help "Puts what a view would show now into the note, as a plain table."
  #:applies (lambda (ctx) (and (context-view ctx) (context-record ctx) #t))
  (let ([view (context-view ctx)] [version (document-record-version (context-record ctx))] [source (document-record-source (context-record ctx))])
    (define (tell! words level) (change-workspace! (message-change (make-message words #:level level))))
    (call-soon
     (lambda ()
       (ask-notes! question (and (path? source) (stem-of-path source))
                   (lambda (a)
                     (cond [(string? a) (tell! a 'warning)]
                           [(null? (answer-groups a)) (tell! "The view shows nothing now, so nothing was put into the note." 'info)]
                           [else (void (run-from-window! view 'replace-text (list (list from to (string-append (answer-table a #:line-break break) after))) version))])))))))

;; name: without the .md. text: what it begins with.
(define-command (open-or-make-note [name value-type] [text value-type])
  #:title "Open or Make a Note" #:help "Opens the note of a name in the first folder of notes. It is made when it is not there."
  (let ([full (string-append name ".md")])
    (check-name full)
    (unless (any-notes-folder?) (raise-user-error "There is no folder of notes yet. Choose File > Add Notes Folder."))
    (define path (build-path (first-notes-folder) full))
    (unless (or (file-exists? path) (link-exists? path))
      (call-with-writing path (lambda (g way) (file-write! (folder-file g way) (string->bytes/utf-8 text)))))
    (call-soon (lambda () (void (open-file! path))))))
