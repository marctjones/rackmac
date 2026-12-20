#lang racket/base
;; Note Types: kinds of note a person makes again and again, each with its own fields, choices and
;; headings, made without writing code (the developers-and-modes plan, B5; Matters generalised).
;;
;;   New Note of Kind...   ask the kind and a title, write the note into the kind's folder with every
;;                         field in its front matter and the kind's headings, and open it
;;   Choose a Value...     for the open note, pick "Status: Done" from the values its kind allows
;;   Notes by Kind         a panel: each kind, with its notes and the value that matters most (Status)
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
         (only-in "../library/api.rkt" library-folder-paths sanitize-note-filename library-index-ready?
                  library-index-notes-with-field library-index-note-field index-note-path index-note-title))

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

;; ---- the Notes by Kind panel ---------------------------------------------------------------------------

;; The field a kind's notes are listed with: its first field with choices (a Project's status), else its
;; first field (a Meeting's date), else none.
(define (detail-field t)
  (define fs (note-type-fields t))
  (define chosen (or (findf (lambda (f) (pair? (note-field-choices f))) fs) (and (pair? fs) (car fs))))
  (and chosen (note-field-name chosen)))

(define (field-text v) (cond [(string? v) v] [(list? v) (string-join v ", ")] [else ""]))

(define (kind-rows)
  (for*/list ([t (in-list (all-note-types))]
              [notes (in-value (library-index-notes-with-field "type" (note-type-name t)))]
              #:when (pair? notes))
    (define df (detail-field t))
    (panel-row (note-type-name t)
               (list (format "~a (~a)" (note-type-name t) (length notes)) "")
               (list 'kind)
               #:children
               (for/list ([n (in-list (sort notes string-ci<? #:key index-note-title))])
                 (define p (index-note-path n))
                 (panel-row p (list (index-note-title n) (if df (field-text (library-index-note-field p df)) ""))
                            (list 'note p))))))

(define (note-row? r) (and r (pair? (panel-row-data r)) (eq? (car (panel-row-data r)) 'note)))

(define-panel notes-by-kind
  #:title "Notes by Kind"
  #:place 'right
  #:view (panel-tree-view
          #:columns '("Note" "Status")
          #:rows kind-rows
          #:empty "No notes of a kind yet. File > New Note of Kind\u2026 starts one."
          #:note (lambda ()
                   (cond [(null? (library-folder-paths)) "Add a Library folder to see its notes."]
                         [(not (library-index-ready?)) "Still reading the Library\u2026"]
                         [else #f]))
          #:refresh-on '(library-index-changed library-changed))
  #:actions (list (panel-action "Open" (lambda (r) (set-current-buffer! (open-file! (cadr (panel-row-data r)))))
                                #:default? #t #:when note-row?)))

(define-command (show-notes-by-kind)
  #:title "Notes by Kind"
  #:menu "View" #:menu-order 47
  #:aliases ("meetings" "projects" "list meetings" "list projects" "project list" "kinds of note")
  #:category "Note Types"
  #:help "List your notes of each kind, like every Project with its status."
  (set-panel-shown! 'notes-by-kind #t))

(define-command (hide-notes-by-kind)
  #:title "Hide Notes by Kind"
  #:category "Note Types"
  #:help "Close the Notes by Kind panel."
  #:when (lambda () (panel-shown? 'notes-by-kind))
  (set-panel-shown! 'notes-by-kind #f))
