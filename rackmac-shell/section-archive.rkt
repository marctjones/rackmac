#lang racket/base
;; Archiving what is finished (rackmac #1023): a heading, or all that are done, go out of a file into its archive, which is a file beside it or a heading in it. A part that brings a kind of text
;; says which that is, and what is written there, under the name of its kind:
;;
;;   (register! 'text-archives 'org (archive-format finished archive))
;;
;; Rackmac makes the file when it is not there, and writes both. The name of the archive can come from the file, and so from a stranger: only a file in the same folder is written, which
;; is of the same family of kinds or has a name that begins with the file's own.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/editor.rkt" rope->string)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write! folder-file) (only-in "../rackmac-kernel/part/text.rkt" document? document-text)
         (only-in "commands.rkt" read-only-document?) "entries.rkt" "file-names.rkt" "files.rkt" "folders.rkt" "menus.rkt" "note-changes.rkt" (only-in "note-texts.rkt" open-text) (only-in "outline.rkt") "section-moves.rkt" "text-tasks.rkt" "workspace.rkt")
(provide archive-section archive-finished)

(define-registry-kind text-archives
  #:key symbol? #:value archive-format? #:role 'task #:access '(notes tasks)
  #:doc "Says which sections of a text of a kind are finished, and where they go when they are archived.")

(define (format-here ctx)
  (define r (context-record ctx))
  (and r (context-view ctx) (document? (document-record-value r)) (not (read-only-document? r)) (own-format 'text-archives (document-record-kind r))))
(define (text-here ctx) (rope->string (document-text (context-value ctx))))

(define-command (archive-section)
  #:title "&Archive Heading" #:repeatable? #f #:applies format-here
  #:help "Moves the heading at the caret, with all under it, out of the file into its archive."
  (let* ([place (heading-place ctx)] [kind (document-record-kind (context-record ctx))] [sections (own-format 'text-sections kind)])
    (unless sections (raise-user-error "Headings cannot be moved in this kind of file."))
    (archive! ctx (lambda (text) (let ([its ((section-format-find sections) text place)]) (if its (list its) '()))) "There is no heading here")))
(define-command (archive-finished)
  #:title "Archive All &Finished" #:repeatable? #f #:applies format-here
  #:help "Moves all headings that are done, with what is under them, out of the file into its archive. One under a task that is still open, or with an open task under it, stays."
  (let ([format-of-it (format-here ctx)]) (archive! ctx (archive-format-finished format-of-it) "Nothing in this file is finished")))

;; which: from the text, the sections that go. The part reads the texts, on a thread beside the window's; the files are read and written on that.
(define (archive! ctx which none)
  (define-values (view kind format-of-it text) (values (context-view ctx) (document-record-kind (context-record ctx)) (format-here ctx) (text-here ctx)))
  (define path (document-record-source (context-record ctx)))
  (define not-done "Nothing was archived")
  (unless (path? path) (raise-user-error "Save this file first. Its archive has its name."))
  (beside-the-window! not-done
    (lambda ()
      (define sections (which text))
      (when (null? sections) (raise-user-error none))
      (define answer ((archive-format-archive format-of-it) text (map first sections) (name-of path)))
      (when (string? answer) (raise-user-error answer))
      (define-values (name start put) (apply values answer))
      (define what (if (null? (rest sections)) (third (first sections)) (format "~a finished headings" (length sections))))
      (define (say! where) (change-workspace! (message-change (make-message (format "~a now in ~a." (if (null? (rest sections)) (format "\u201C~a\u201D is" what) (string-append what " are")) where)))))
      (cond
        [(not name)
         (define edits (let ([its (put (without-sections text sections))]) (edits-around sections (first its) (second its))))
         (lambda () (change-here! view text edits) (say! "the archive of this file"))]
        [else
         (define to (archive-path path name kind))
         (lambda ()
           (define there? (and (or (open-text to) (file-exists? to)) #t))
           (define before (if there? (text-now to) start))
           (beside-the-window! not-done
             (lambda ()
               (define its (put before))
               (lambda ()
                 ;; made first, with what every such archive begins with, so that the rest is a change of two files that can be taken back
                 (unless there?
                   (check-free to)
                   (call-with-writing to (lambda (g way) (file-write! (folder-file g way) (string->bytes/utf-8 start)))))
                 (move-section! what #:to (note-change to before (list (list (first its) (first its) (second its))))
                                #:from (note-change path text (map (lambda (s) (list (first s) (second s) "")) sections)))
                 (say! (format "\u201C~a\u201D. Undo Rename, Move or Replace in the menu File takes it back" name))))))]))))

(define (archive-path path name kind)
  (define to (and (not (problem-with-name name)) (build-path (path-only path) name)))
  (define its-kind (and to (document-kind-name (kind-for to))))
  (unless (and to (or (string-prefix? name (name-of path)) (kind-is-a? its-kind kind (current-registry))))
    (raise-user-error (format "this file has its archive in \u201C~a\u201D, and Rackmac only writes one that is beside it and of its kind" name)))
  to)

(void (register! 'menu-item 'archive-section (menu-item (list 'when-it-applies 'archive-section) 'edit 60 20))
      (register! 'menu-item 'archive-finished (menu-item (list 'when-it-applies 'archive-finished) 'edit 60 30)))
