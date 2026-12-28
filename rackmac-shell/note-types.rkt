#lang racket/base
;; Types of note, made and used without code (rackmac #692, #905, #902). A template is a note in the folder Templates of a folder of notes. New from Template asks for what it
;; wants to know, in a form, and makes the note where it says. New Type of Note makes a template from a form, and Note Fields (markdown-properties.rkt) shows the fields of a note in one.
;; What a template says is read by rackmac-notes/note-types.rkt, as data. Some come with Rackmac, and a part can bring more, each an entry of the kind `note-type`.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon choice column computed row scroll-area signal signal-peek signal-ref signal-set! signal-view text text-field)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write! folder-file folder-make! folder-subfolder)
         "../rackmac-notes/blanks.rkt" "../rackmac-notes/note-types.rkt"
         "blank-form.rkt" "date-words.rkt" (only-in "day-note.rkt" usual-blanks) "entries.rkt" "file-names.rkt" "files.rkt" "folders.rkt" "menus.rkt" (only-in "note-changes.rkt" change-note! note-change text-now) "picker.rkt")
(provide note-template-type new-from-template new-note-type change-note-type list-notes-of-type
         (contract-out
          [note-type-named (-> string? (or/c #f note-type?))]            ; by what a note says after `type:`
          [asked-for (->* (note-field?) ((or/c #f string?)) asked?)]))    ; with what is there now, or as in a new note

(define-registry-kind note-type
  #:key symbol? #:value note-template?
  #:doc "A type of note for New from Template: its name, and the note that new ones begin as.")

(define (ready-made! key name . lines) (void (register! 'note-type key (note-template name (string-append (string-join lines "\n") "\n")))))
(ready-made! 'meeting "Meeting"
             "---" "template: true" "type: Meeting" "template.folder: Meetings" "template.name: \"{{date}} {{title}}\"" "field.date: today" "field.attendees: text" "field.project: text" "---"
             "# {{title}}" "" "## Agenda" "" "" "## Notes" "" "" "## Actions" "" "- [ ] ")
(ready-made! 'project "Project"
             "---" "template: true" "type: Project" "template.folder: Projects" "field.status: [planned, active, on hold, done]" "field.owner: text" "field.due: day" "---"
             "# {{title}}" "" "## Goal" "" "" "## Tasks" "" "- [ ] " "" "## Log" "")
;; A folder with its note, so that what belongs to the matter can be kept beside it.
(ready-made! 'matter "Matter"
             "---" "template: true" "type: Matter" "template.folder: \"Matters/{{title}}\"" "field.client: text" "field.number: text" "field.court: text" "field.status: [open, on hold, closed]" "field.opened: today" "---"
             "# {{title}}" "" "## Summary" "" "" "## People" "" "" "## Tasks" "" "- [ ] " "" "## Log" "")

;; ---- the templates there are ------------------------------------------------------------------------

(define its-folder "Templates")
;; path: of its file, or #f for one that a part brought, whose text it then has.
(struct template (name path text)
  #:transparent
  #:methods gen:presentable [(define (present-title t) (template-name t)) (define (present-text t) (template-name t))])
(define (stem path) (path->string (path-replace-extension (file-name-from-path path) #"")))
(define (same-name? a b) (string=? (string-foldcase a) (string-foldcase b)))
(define (its-text t) (or (template-text t) (text-now (template-path t))))
(define (its-type t) (read-note-type (its-text t) (template-name t)))

;; The person's own, and then those that parts brought, but for one that the person has another of.
(define (templates)
  (define own
    (for*/list ([folder (in-list (all-notes-folders))] [its (in-value (build-path folder its-folder))] #:when (directory-exists? its)
                [name (in-list (with-handlers ([exn:fail:filesystem? (lambda (_) '())]) (directory-list its)))]
                #:when (let ([s (path->string name)]) (and (note-name? s) (not (string-prefix? s ".")) (file-exists? (build-path its name)))))
      (template (stem name) (build-path its name) #f)))
  (define brought (for/list ([e (in-list (registry-entries 'note-type))]) (template (note-template-name (entry-value e)) #f (note-template-text (entry-value e)))))
  (sort (append own (filter (lambda (b) (not (ormap (lambda (t) (same-name? (template-name t) (template-name b))) own))) brought)) string-ci<? #:key template-name))
(define (note-type-named name)
  (for*/first ([t (in-list (templates))]
               ;; one that cannot be read is of no use here, and no reason to fail
               [type (in-value (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the template ~a was not read: ~a" (template-name t) (exn-message e)) #f)]) (its-type t)))]
               #:when (and type (same-name? (note-type-name type) name)))
    type))

(define-presentation-type note-template
  #:contract template? #:noun "type of note" #:examples (list (template "Meeting" #f "# {{title}}\n")) #:candidates (lambda (_ctx) (templates))
  #:doc "A template that new notes are made from.")

(define (needs-folder!) (unless (any-notes-folder?) (raise-user-error "There is no folder of notes yet. Choose File > Add Notes Folder.")))
(define (there? path) (or (file-exists? path) (directory-exists? path) (link-exists? path)))
;; Writes a new file in a folder of notes, with the folders in it that lead there.
(define (write-new! path text)
  (check-free path)
  (call-with-writing path
    (lambda (g way)
      (define above (path-only way))
      (when above (folder-make! (folder-subfolder g (path->string (path->directory-path above)))))
      (file-write! (folder-file g way) (string->bytes/utf-8 text)))))
;; What a form gave is asked for anew where it cannot be done, so that nothing that was typed is lost.
(define (problem-of thunk) (with-handlers ([exn:fail? exn-message]) (thunk) #f))

;; ---- a new note -------------------------------------------------------------------------------------

(define (asked-for f [now #f])
  (define kind (note-field-kind f))
  (asked (note-field-name f) (if (eq? kind 'today) 'day kind)
            (or now (cond [(eq? kind 'today) (today)] [(eq? kind 'yes-or-no) "no"] [(list? kind) (first kind)] [else ""]))))

;; A value in a file's name or a folder's, where some characters cannot be.
(define (for-a-name s) (string-trim (string-normalize-spaces (regexp-replace* #px"[/\\\\:*?\"<>|\u0000-\u001F]+" s "-")) #px"[-. ]+"))
(define ((answered answers) key)
  (define v (hash-ref answers key ""))
  (if (string=? v "") ((usual-blanks (today)) key) v))
(define (filled-name words value-of) (for-a-name (fill-blanks words (lambda (key) (for-a-name (or (value-of key) ""))))))
(define (place-for t type answers)
  (define value-of (answered answers))
  (define words (if (string=? (note-type-file-name type) "") "{{title}}" (note-type-file-name type)))
  ;; in a file's name a day is as in 2027-01-08, by which files sort
  (define name (filled-name words (lambda (key) (if (and (string=? key "date") (string=? (hash-ref answers "date" "") "")) (today) (value-of key)))))
  (when (string=? name "") (raise-user-error (if (regexp-match? #rx"{{" words) "The note needs a title." "The template gives its notes no name.")))
  (define folders
    (for/list ([step (in-list (string-split (note-type-folder type) "/"))])
      ;; one that leads out of the folder of notes is told, and not put right
      (when (null? (blank-names step)) (check-name (string-trim step)))
      (define its (filled-name step value-of))
      (check-name its)
      its))
  (define full (string-append name ".md"))
  (check-name full)
  (define base (if (template-path t) (let-values ([(folder _way) (added-folder-of (template-path t))]) (or folder (first-notes-folder))) (first-notes-folder)))
  (build-path (apply build-path base folders) full))

(define-command (new-from-template [template note-template-type #:prompt "Type of note"])
  #:title "New from Te&mplate\u2026" #:repeatable? #f
  #:help "Makes a note of a type, such as Meeting or Project: asks for its title and its fields, and puts it in the folder for them. Your own types are the notes in the folder Templates."
  (let ()
    (needs-folder!)
    (define text (its-text template))
    (define type (its-type template))
    (define usual (usual-blanks (today)))
    (define questions (map asked-for (type-questions text type usual)))
    (define (make! answers)
      (when answers
        (try! "The note was not made"
              (lambda ()
                (define path (place-for template type answers))
                (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
                (define note (note-from-template text (answered answers)))
                (write-new! path note)
                (void (open-file! path))))))
    (call-soon
     (lambda ()
       (if (null? questions)
           (make! (hash))
           (ask-questions! (string-append "New " (template-name template)) questions "Make Note" make!
                           #:hint "What is left empty can be filled in later." #:problem (lambda (answers) (problem-of (lambda () (check-free (place-for template type answers)))))))))))

;; ---- making a type ----------------------------------------------------------------------------------

(define kinds '((text . "Text") (day . "Day") (today . "Day, today at first") (number . "Number") (yes-or-no . "Yes or no") (choices . "One of these")))
(struct line (name kind choices))        ; signals: of a field in the form

(define (words-between s) (filter (lambda (w) (not (string=? w ""))) (map string-normalize-spaces (string-split s (if (regexp-match? #rx";" s) ";" ",")))))
(define (choices-in-words all) (string-join all (if (ormap (lambda (c) (regexp-match? #rx"," c)) all) "; " ", ")))

;; first: the type as it is, or #f for a new one. problem: of a type, why it cannot be made. give!: is given (list type headings), or #f.
(define (type-form first-type action problem give!)
  (define (line-of f)
    (define kind (note-field-kind f))
    (line (signal (note-field-name f)) (signal (if (list? kind) 'choices kind)) (signal (if (list? kind) (choices-in-words kind) ""))))
  (define (start get) (signal (if first-type (get first-type) "")))
  (define name (start note-type-name))
  (define folder (start note-type-folder))
  (define file-name (start note-type-file-name))
  (define headings (signal ""))
  (define fields (signal (if first-type (map line-of (note-type-fields first-type)) (list (line-of (note-field "" 'text)))) #:equal? eq?))
  (define wrong (signal #f))
  (define (typed its label hint)
    (text-field (signal-peek its) #:name label #:placeholder hint #:on-edit (lambda (s) (signal-set! its s) (signal-set! wrong #f)) #:on-enter accept!))
  (define (accept! . _)
    (define lines (filter (lambda (l) (not (and (string=? (string-trim (signal-peek (line-name l))) "") (string=? (signal-peek (line-choices l)) "")))) (signal-peek fields)))
    (define empty-list (findf (lambda (l) (and (eq? (signal-peek (line-kind l)) 'choices) (null? (words-between (signal-peek (line-choices l)))))) lines))
    (define type
      (note-type (string-normalize-spaces (signal-peek name)) (string-trim (signal-peek folder)) (string-trim (signal-peek file-name))
                 (for/list ([l (in-list lines)])
                   (define kind (signal-peek (line-kind l)))
                   (note-field (string-normalize-spaces (signal-peek (line-name l))) (if (and (eq? kind 'choices) (not empty-list)) (remove-duplicates (words-between (signal-peek (line-choices l)))) (if (eq? kind 'choices) 'text kind))))))
    (define why (or (problem-with-type type)
                    (and empty-list (format "Write what \u201C~a\u201D can be, with commas between." (signal-peek (line-name empty-list))))
                    (problem type)))
    (if why (signal-set! wrong why) (give! (list type (words-between (signal-peek headings))))))
  (define (the-field l i)
    (define number (add1 i))
    (column #:gap 4 #:align 'stretch
            (row #:gap 6 #:align 'center
                 (column #:grow 1 #:align 'stretch (typed (line-name l) (format "Field ~a" number) "such as client"))
                 (choice (map cdr kinds) #:name (format "Kind of field ~a" number) #:selection (index-where kinds (lambda (k) (eq? (car k) (signal-peek (line-kind l)))))
                         #:on-change (lambda (i) (signal-set! (line-kind l) (car (list-ref kinds i)))))
                 (button "Remove" #:name (format "Remove field ~a" number) #:style-class 'subtle #:action (lambda () (signal-set! fields (remq l (signal-peek fields))))))
            (signal-view (line-kind l) (lambda (kind) (if (eq? kind 'choices) (typed (line-choices l) (format "Choices of field ~a" number) "planned, active, done") (column))))))
  (column #:grow 1 #:gap 8 #:align 'stretch
          (scroll-area #:grow 1
                       (column #:gap 6 #:align 'stretch
                               (text "Name") (typed name "Name" "such as Client Call")
                               (text "Folder for its notes") (typed folder "Folder for its notes" "such as Calls")
                               (text "What is asked for each time, beside the title")
                               (signal-view fields (lambda (all) (apply column #:gap 6 #:align 'stretch (for/list ([l (in-list all)] [i (in-naturals)]) (the-field l i)))))
                               (row (button "Add Field" #:action (lambda () (signal-set! fields (append (signal-peek fields) (list (line-of (note-field "" 'text))))))))
                               (if first-type (column) (column #:gap 6 #:align 'stretch (text "Headings in each note") (typed headings "Headings in each note" "such as Summary, Next Steps")))
                               (text "Name of each file, when it is not the title") (typed file-name "Name of each file" "such as {{day}} {{title}}")))
          (text (computed (lambda () (or (signal-ref wrong) ""))) #:wrap? #t #:live 'polite #:visible? (computed (lambda () (and (signal-ref wrong) #t))))
          (row #:gap 8 (column #:grow 1) (button "Cancel" #:action (lambda () (give! #f))) (button action #:style-class 'accent #:action accept!))))

(define (ask-type! title first-type action problem finish)
  (define give! (show-over! title (lambda () (type-form first-type action problem (lambda (answer) (give! answer)))) (lambda (answer) (when answer (apply finish answer)))))
  (void))

(define (template-place name) (build-path (first-notes-folder) its-folder (string-append name ".md")))
;; Blanks in a folder's name are no trouble: what goes in them is made to fit.
(define (check-place type)
  (for ([step (in-list (string-split (note-type-folder type) "/"))]) (check-name (fill-blanks (string-trim step) (lambda (_) "x"))))
  (unless (string=? (note-type-file-name type) "") (check-name (fill-blanks (string-append (note-type-file-name type) ".md") (lambda (_) "x")))))

(define-command (new-note-type)
  #:title "New T&ype of Note\u2026" #:repeatable? #f
  #:help "Makes a type of note of your own from a form: its name, the folder for its notes, what is asked for each time, and its headings. New from Template then has it."
  (let ()
    (needs-folder!)
    (define (problem type)
      (define name (note-type-name type))
      (problem-of (lambda ()
                    (check-name (string-append name ".md"))
                    (check-place type)
                    (when (ormap (lambda (t) (same-name? (template-name t) name)) (templates))
                      (raise-user-error (format "There is a type of note named \u201C~a\u201D already. Change Type of Note changes it." name))))))
    (call-soon
     (lambda ()
       (ask-type! "New Type of Note" #f "Make Type" problem
                  (lambda (type headings)
                    (try! "The type of note was not made"
                          (lambda ()
                            (define path (template-place (note-type-name type)))
                            (write-new! path (new-type-text type headings))
                            (void (open-file! path))))))))))

(define-command (change-note-type [template note-template-type #:prompt "Type of note"])
  #:title "Change Type of Note\u2026" #:repeatable? #f
  #:help "Changes what a type of note asks for, and where its notes go, in the same form. What new notes begin with is in the template, which opens. Notes that are there already stay as they are."
  (let ()
    (needs-folder!)
    (define text (its-text template))
    (call-soon
     (lambda ()
       (ask-type! "Change Type of Note" (its-type template) "Change Type" (lambda (type) (problem-of (lambda () (check-place type))))
                  (lambda (type _headings)
                    (try! "The type of note was not changed"
                          (lambda ()
                            (define new (change-type-text text type))
                            (define path (or (template-path template) (template-place (template-name template))))
                            (cond [(not (template-path template)) (write-new! path new)]
                                  [(not (string=? new text)) (change-note! (note-change path text (list (list 0 (string-length text) new))))])
                            (void (open-file! path))))))))))

;; ---- a list of its notes ----------------------------------------------------------------------------

(define-command (list-notes-of-type [template note-template-type #:prompt "Type of note"])
  #:title "&List Notes of a Type\u2026" #:repeatable? #f
  #:help "Opens a note that lists all your notes of a type with their fields, such as every project with its status, and stays up to date. It is made the first time."
  (let ()
    (needs-folder!)
    (define type (its-type template))
    (define name (string-append "List of " (for-a-name (note-type-name type))))
    (define path (build-path (first-notes-folder) (string-append name ".md")))
    (try! "The list was not made"
          (lambda ()
            (unless (there? path) (write-new! path (format "# ~a\n\n```view\n~a\n```\n" name (type-list-question type))))
            (void (open-file! path))))))

(for ([item (in-list '((new-from-template 20 6) (new-note-type 50 41) (change-note-type 50 42) (list-notes-of-type 10 17)))])
  (void (register! 'menu-item (first item) (menu-item (first item) 'file (second item) (third item)))))
