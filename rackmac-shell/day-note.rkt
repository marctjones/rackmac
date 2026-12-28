#lang racket/base
;; Today's Note (rackmac #1020): an ordinary note for each day, in the folder Daily Notes of the person's first folder of notes. It is made the first time that it is
;; opened, from the note Template there when there is one. In a template {{date}} stands for the day in words and {{day}} for 2027-01-08, as after "due".
(require racket/contract/base racket/list racket/string (only-in "../rally/rally/main.rkt" call-soon)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write! folder-file folder-make! folder-subfolder)
         (only-in "../rackmac-markdown/outline.rkt" date/c) "../rackmac-notes/blanks.rkt" "count-days.rkt" "date-words.rkt" "files.rkt" "folders.rkt" "menus.rkt" (only-in "note-changes.rkt" text-now))
(provide todays-note day-note-template
         (contract-out
          [usual-blanks (-> date/c (-> string? (or/c #f string?)))]     ; for fill-blanks: {{date}} and {{day}}
          [as-a-note (-> string? string?)]))

(define its-folder "Daily Notes")
(define (its-path name) (build-path (first-notes-folder) its-folder name))
(define (there? path) (or (file-exists? path) (link-exists? path)))
(define usual "# {{date}}\n\n")
(define ready-made (string-append "---\ntemplate: true\n---\n" usual "## Plan\n\n\n## Notes\n\n"))

(define (filled template day) (fill-blanks (as-a-note template) (usual-blanks day)))
;; What fills itself in any text that is used again.
(define ((usual-blanks day) key) (case key [("date") (whole-day day)] [("day") day] [else #f]))
;; Without the line that says that it is a template, and without its front matter when that was all.
(define (as-a-note text)
  (define m (regexp-match #px"^(---[ \t]*\r?\n)(.*?\r?\n)??((?:---|[.]{3})[ \t]*\r?\n)(.*)$" text))
  (define fields (and m (regexp-replace #px"(?m:^)template[ \t]*:[^\n]*\n" (or (third m) "") "")))
  (cond [(not m) text] [(string=? (string-trim fields) "") (fifth m)] [else (string-append (second m) fields (fourth m) (fifth m))]))

;; content: gives the text of one that is not there yet.
(define (open-or-make! name content)
  (unless (any-notes-folder?) (raise-user-error "There is no folder of notes yet. Choose File > Add Notes Folder."))
  (define path (its-path name))
  (try! "The note was not made"
        (lambda ()
          (unless (there? path)
            (define text (content))
            (call-with-writing path (lambda (g way) (folder-make! (folder-subfolder g its-folder)) (file-write! (folder-file g way) (string->bytes/utf-8 text)))))
          (void (open-file! path)))))

(define-command (todays-note)
  #:title "Today\u2019s Not&e" #:repeatable? #f
  #:help "Opens the note of today, in the folder Daily Notes of your first folder of notes. It is made the first time, from your template if you have one."
  (let ([day (today)])
    (open-or-make! (string-append day ".md")
                   (lambda ()
                     (define template (its-path "Template.md"))
                     (filled (if (there? template) (text-now template) usual) day)))))
(define-command (day-note-template)
  #:title "Template for Today\u2019s Note" #:repeatable? #f
  #:help "Opens the note that each new note of the day begins as. {{date}} in it becomes the day, and {{day}} the day as in 2027-01-08. Its own tasks do not show in Today."
  (open-or-make! "Template.md" (lambda () ready-made)))

(void (register! 'menu-item 'todays-note (menu-item 'todays-note 'file 10 14))
      (register! 'menu-item 'day-note-template (menu-item 'day-note-template 'file 50 40)))
