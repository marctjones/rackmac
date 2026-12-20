#lang racket/base
;; Note Types: kinds of note a person makes again and again, each with its own fields, choices and
;; headings, made without writing code (the developers-and-modes plan, B5; Matters generalised).
;;
;;   New Note of Kind...   ask the kind and a title, write the note into the kind's folder with every
;;                         field in its front matter and the kind's headings, and open it
;;   Choose a Value...     for the open note, pick "Status: Done" from the values its kind allows
;;
;; Two kinds ship as examples, Meeting and Project. A person adds more in an init file or an
;; extension with define-note-type! (rackmac/ext/note-types/api); a no-code form for that, writing
;; a `#lang rackmac/note-type` file, is the next step (owner decision 5, 2026-12-20).
;;
;; Written as an outside author would: rackmac/api, its own folder, the doors of Markdown and the
;; Library, and Racket's own libraries (tests/note-types-test.rkt checks the imports).
(require racket/class racket/file racket/string
         "../../api.rkt"
         "../../date-text.rkt"
         "api.rkt"
         (only-in "../markdown/api.rkt" front-matter-field-edit edit-start edit-end edit-text)
         (only-in "../library/api.rkt" library-folder-paths sanitize-note-filename))

(module load-order racket/base (provide priority) (define priority 90))

(provide new-typed-note! (all-from-out "api.rkt"))

(declare-extension! #:name "Note Types" #:version "0.1" #:requires-api 1
                    #:doc "Kinds of note, like Meeting or Project, each with its own fields and headings.")

;; ---- the two examples -------------------------------------------------------------------------------

(define-note-type! "Meeting"
  #:folder "Meetings"
  #:fields (list (make-note-field "date" #:default (lambda () (date-string)))
                 (make-note-field "attendees")
                 (make-note-field "project"))
  #:sections '("Agenda" "Notes" "Actions")
  #:doc "Notes from a meeting: who came, what was said, what happens next.")

(define-note-type! "Project"
  #:folder "Projects"
  #:fields (list (make-note-field "status" #:choices '("planned" "active" "on hold" "done"))
                 (make-note-field "owner")
                 (make-note-field "due"))
  #:sections '("Goal" "Tasks" "Log")
  #:doc "A piece of work with a goal, an owner and a due date.")

;; ---- making a note ------------------------------------------------------------------------------------

;; Writes a new note of type `t` titled `title` and returns its path, or #f (no Library folder, or a
;; title with nothing usable in it). An existing note of that name is opened, never overwritten.
(define (new-typed-note! t title)
  (define folders (library-folder-paths))
  (define file (sanitize-note-filename title))
  (cond
    [(null? folders) (message "Add a Library folder first: new notes go in it.") #f]
    [(not file) (message "Give the note a title with letters or digits.") #f]
    [else
     (define dir (if (note-type-folder t) (build-path (car folders) (note-type-folder t)) (string->path (car folders))))
     (define p (build-path dir (string-append file ".md")))
     (unless (file-exists? p)
       (make-directory* dir)
       (call-with-atomic-output-file p (lambda (out _tmp) (write-string (new-typed-note-text t (string-trim title)) out))))
     (path->string p)]))

(define (type-spec)
  (ask-choice "Kind of note"
              (lambda () (for/list ([t (in-list (all-note-types))])
                           (list (note-type-name t) (note-type-doc t) (note-type-name t))))
              #:describe "a kind of note"))

(define-command (new-note-of-kind [kind (type-spec)] [title (ask-text "Title")])
  #:title "New Note of Kind\u2026"
  #:menu "File" #:menu-order 16
  #:icon "new"
  #:aliases ("new meeting" "new project" "meeting notes" "new typed note" "note template" "new record")
  #:category "Note Types"
  #:help "Start a note of a kind, like Meeting or Project, with its fields and headings filled in."
  #:doc "Choose a kind of note and give a title. The note goes in the kind's folder in your first Library folder, with the kind's fields in its front matter and its headings, and opens."
  (define t (find-note-type kind))
  (define p (and t (new-typed-note! t title)))
  (when p (set-current-buffer! (open-file! p))))

;; ---- choosing a value ----------------------------------------------------------------------------------

(define (current-typed-note)
  (define b (current-buffer))
  (and b (text-buffer? b) (eq? (send b get-mode) 'markdown-mode) (not (buffer-read-only-reason b))
       (let ([t (note-type-of (buffer-string b))]) (and t (pair? (field-choice-items t)) b))))

(define (value-spec)
  (ask-choice "Value"
              (lambda ()
                (define b (current-typed-note))
                (if b (field-choice-items (note-type-of (buffer-string b))) '()))
              #:describe "a field's value"))

(define-command (choose-note-value [pick (value-spec)])
  #:title "Choose a Value\u2026"
  #:aliases ("set status" "change status" "mark as" "set value" "pick value")
  #:category "Note Types"
  #:help "Set one of this note's fields to a value its kind allows, like Status: Done."
  #:when (lambda () (and (current-typed-note) #t))
  (define b (current-typed-note))
  (define parts (string-split pick "\t" #:trim? #f))
  (when (and b (= 2 (length parts)))
    (define e (front-matter-field-edit (buffer-string b) (car parts) (cadr parts)))
    (replace-range! (edit-start e) (edit-end e) (edit-text e) b)))
