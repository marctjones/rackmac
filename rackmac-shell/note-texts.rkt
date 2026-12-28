#lang racket/base
;; The texts of many notes, for what looks through all of them: the search, what links to a note, and renaming one. They are read in the background, and
;; kept, so that the next time only files that changed since are read. A note that is open counts as it is on the screen.
(require racket/contract/base racket/list racket/promise
         (only-in "../rally/rally/main.rkt" call-soon signal-peek) (only-in "../rally/rally/editor.rkt" rope->string)
         (only-in "../rally/rally/platform/files.rkt" cloud-only?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-sheets/encoding.rkt" utf-8->text) (only-in "../rackmac-kernel/part/kernel.rkt" file-read) (only-in "../rackmac-kernel/part/text.rkt" document? document-text)
         (only-in "../rackmac-markdown/outline.rkt" item-line-kind outline-item-item outline-item-workflow outline-item? outline-tasks) (only-in "../rackmac-markdown/edits.rkt" front-matter-field) "note-links.rkt" "workspace.rkt")
(provide (contract-out
          [struct note-text ([file grant?] [text string?] [the-links promise?] [the-tasks promise?])]
          [note-text-path (-> note-text? path?)]
          [note-text-links (-> note-text? (listof note-link?))]
          [note-text-tasks (-> note-text? (listof outline-item?))]       ; those that are open or in progress; none of a template
          [template? (-> string? boolean?)]                    ; whether the text of a note says so of itself (docs/OUTLINE-FORMAT.md, 2)
          ;; files: grants to read them. work: is given the notes that can be read, in the order of the files, and the files of those that were left out, on a thread
          ;; of its own. done: what work gave, on the window's thread. For the window's thread.
          [with-note-texts! (-> (listof grant?) (-> (listof note-text?) (listof path?) any/c) (-> any/c any) void?)]
          [notes-index (-> (listof note-text?) (listof path?) note-index?)]          ; of what work is given
          [open-texts (-> (hash/c path? any/c))]                ; a rope for each file that is open
          [open-text (-> path? (or/c #f string?))]))           ; of a note that is open

(struct note-text (file text the-links the-tasks))
(define (path-of file) (string->path (cadr (grant-request file))))
(define (note-text-path n) (path-of (note-text-file n)))
(define (note-text-links n) (force (note-text-the-links n)))
(define (note-text-tasks n) (force (note-text-the-tasks n)))
(define (make file text)
  (define (read what proc)
    (delay/sync (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the ~a of ~a were not read: ~a" what (path-of file) (exn-message e)) '())]) (proc))))
  (note-text file text (read "links" (lambda () (links-in text (path-of file)))) (read "tasks" (lambda () (tasks-in text)))))
;; Most notes have none, and need no parse: no box that is not ticked, and no heading that starts with a word in capitals.
(define may-have-tasks #px"(?m:^[ \t>]*(?:[-*+]|[0-9]{1,9}[.)])[ \t]+\\[[ /]\\]|^[ >]{0,9}#{1,6}[ \t]+[A-Z][A-Z0-9_-]*(?:[ \t]|$))")
(define (tasks-in text)
  (if (and (regexp-match? may-have-tasks text) (not (template? text)))
      (filter (lambda (t) (memq (item-line-kind (outline-item-item t) (outline-item-workflow t)) '(open in-progress))) (outline-tasks text))
      '()))

(define (template? text) (equal? (front-matter-field text "template") "true"))

(define kept-aliases (make-weak-hasheq))      ; note-text -> its other names. Only a task that has the turn uses it
(define (aliases-of n) (or (hash-ref kept-aliases n #f) (let ([its (aliases-in (note-text-text n))]) (hash-set! kept-aliases n its) its)))
(define (notes-index notes left-out)
  (make-note-index (append (map (lambda (n) (cons (note-text-path n) (aliases-of n))) notes) (map list left-out))))

(define most-bytes 2000000)       ; a larger one is no note that a person wrote

;; path -> (cons facts note-text), of files as they were read. Only a task that has the turn uses it.
(define kept (make-hash))
(define kept-open (make-weak-hasheq))      ; the rope of a note that is open -> note-text
(define turn (make-semaphore 1))

(define (open-texts)
  (for*/hash ([r (in-hash-values (workspace-documents (signal-peek shown-signal)))] [path (in-value (document-record-source r))]
              #:when (and (path? path) (document? (document-record-value r))))
    (values path (document-text (document-record-value r)))))
(define (open-text path) (let ([t (hash-ref (open-texts) path #f)]) (and t (rope->string t))))

(define (with-note-texts! files work done)
  (define open (open-texts))
  (void
   (spawn-task #:name 'read-notes
     (lambda (_w)
       (call-with-semaphore turn
         (lambda ()
           (define texts (for/list ([f (in-list files)]) (cond [(hash-ref open (path-of f) #f) => (lambda (t) (from-screen f t))] [else (from-disk f)])))
           (define left-out (for/list ([f (in-list files)] [t (in-list texts)] #:unless t) (path-of f)))
           (define made (work (filter values texts) left-out))
           (call-soon (lambda () (done made)))))))))

;; A note that is open and was not changed since is not read again either.
(define (from-screen file rope)
  (define had (hash-ref kept-open rope #f))
  (cond [(and had (equal? (path-of (note-text-file had)) (path-of file))) (if (grant-live? (note-text-file had)) had (struct-copy note-text had [file file]))]
        [else (define n (make file (rope->string rope)))
              (hash-set! kept-open rope n)
              n]))

;; Whether a file is as it was when it was read. This is asked of every note each time, and gives nothing that is in one, so it does not go by the door, which
;; looks at each folder on the way: 3,000 notes took a second and more. What is read does.
(define (facts-of path) (and (file-exists? path) (hasheq 'size (file-size path) 'modified (file-or-directory-modify-seconds path))))

;; #f for one that is gone, too large, no text, or only in the cloud: reading that would fetch it.
(define (from-disk file)
  (define path (path-of file))
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define facts (facts-of path))
    (define had (hash-ref kept path #f))
    (cond
      [(not facts) (hash-remove! kept path) #f]
      ;; the same file and links, by the grant of now
      [(and had (equal? (car had) facts)) (let ([n (cdr had)]) (if (grant-live? (note-text-file n)) n (struct-copy note-text n [file file])))]
      [(or (> (hash-ref facts 'size) most-bytes) (cloud-only? path)) #f]
      [else
       (define n (make file (or (utf-8->text (file-read file)) (raise-user-error "It is not in UTF-8."))))
       ;; the time of a change is in whole seconds: one that was changed just now can change again and look the same
       (if (> (- (current-seconds) (hash-ref facts 'modified)) 2) (hash-set! kept path (cons facts n)) (hash-remove! kept path))
       n])))
