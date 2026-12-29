#lang racket/base
;; Folders of notes in a panel (docs/SERVICES.md §7.7). A person adds a folder by picking it in the system's dialog, and that is their
;; approval: the service `folders`, whose provider is a part, is given a grant to read that folder and nothing else, and answers with
;; the rows. A row's value is again a grant, for the one file or folder, so any command that takes a file takes a row.
;;
;; Making and deleting a note here, and renaming one (note-rename.rkt), is the window's own work, by commands. Each run has a grant to write in the one added folder that the
;; note is in, which ends with the run, and the doors refuse what leads out of it.
;;
;; The paths are kept for the next start, and each start makes new grants of them. Taking a folder away ends its grant, and with
;; it those of its rows.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon choose-file computed recent-files set-clipboard-text! setting signal signal-observe! signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/documents.rkt" document-unsaved document-set-ref)
         (only-in "../rally/rally/platform/files.rkt" file-change-kind reveal! stop-watch! watch-folder)
         "../rackmac-kernel/main.rkt"
         (only-in "../rackmac-kernel/part/kernel.rkt" file-delete! file-facts file-trash! file-write! folder-file) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "entries.rkt" "file-names.rkt" "files.rkt" "keys.rkt" "links.rkt" "menus.rkt" "note-tags.rkt" "note-texts.rkt" "panel.rkt" "panels.rkt" "picked.rkt" "registry-changes.rkt" "text-tasks.rkt" "workspace.rkt")
(provide (contract-out
          ;; proc: is given a grant to read each note, by the names of their files, on the window's thread, once the folders were listed.
          ;; tasks?: with the files that a part knows the tasks of (text-tasks.rkt), which are no notes.
          [call-with-notes! (->* ((-> (listof grant?) any)) (#:tasks? any/c) void?)]
          [listed-task-files (-> hash?)]               ; the notes and those files, as below
          [listed-notes (-> hash?)]                    ; path -> grant, as they were listed last; a signal's value
          [any-notes-folder? (-> boolean?)]
          [first-notes-folder (-> (or/c #f path?))]
          [all-notes-folders (-> (listof path?))]
          [notes-written (-> any/c)]                   ; another value after each time that something wrote in a note; a signal's
          ;; proc: is given a grant to write in the added folder that has the path, and the path's name in it. Raises when none has.
          [added-folder-of (-> path? (values (or/c #f path?) (or/c #f string?)))]
          [call-with-writing (-> path? (-> grant? string? any) any)]
          ;; Does it on the window's thread, says what goes wrong, with these words before it, and lists the notes again.
          [try! (-> string? (-> any) any)]
          [tell! (-> string? any)]
          [name-of (-> path? string?)]
          [grant-for? (-> symbol? any/c boolean?)]
          [check-name (-> string? any)] [check-free (-> path? any)]          ; for a file; they raise what is for the person
          [with-ending (-> string? string? string?)])
         add-notes-folder remove-notes-folder refresh-notes open-note new-note delete-note open-listed-file delete-file-here show-in-folder copy-path show-all-files show-only-notes show-library
         note-file-type other-file-type listed-file-type folder-with-notes-type)

;; (list-notes folders whole endings answer): it calls answer with the rows, from any thread, once it has looked. whole: those of the folders whose other files the
;; person wants to see too. endings: those of the names of the files that are listed in the others, in small letters.
(define slot-doc "Lists the notes, or all files, in the folders that a person added.")
(void
 (register! 'service-slot 'folders
            (make-service-slot 'folders (-> (listof grant?) (listof grant?) (listof string?) (-> (listof panel-item?) any) any) #f #:deadline 200 #:doc slot-doc)
            #:doc slot-doc)
 (register! 'setting 'services.folders
            (make-setting-spec 'services.folders symbol? 'default #:doc "Which provider the service folders uses.")))

;; ---- the folders ------------------------------------------------------------------------------------

(define kept (setting 'notes-folders '() #:contract (listof string?)))   ; their paths, in the order they were added
(define whole (setting 'folders-with-all-files '() #:contract (listof string?)))      ; those of them that show every file

(define grants (make-hash))    ; path -> the grant of this run
(define (grant-of path)
  (define had (hash-ref grants path #f))
  (cond [(and had (grant-live? had)) had]
        [else (define new (make-grant (list 'folder (string->immutable-string path) 'read)))
              (hash-set! grants path new)
              new]))
(define (request-path g) (cadr (grant-request g)))
(define (grant-for? kind v) (and (grant? v) (eq? (car (grant-request v)) kind)))
(define (added? v) (and (grant-for? 'folder v) (member (request-path v) (signal-peek kept)) #t))

;; The added folder that the path is in, or is, and the way from it; #f and #f for none. The innermost, where one is in another.
(define (added-folder-of path)
  (define steps (explode-path path))
  (define found
    (for*/list ([folder (in-list (signal-peek kept))] [its (in-value (explode-path folder))]
                #:when (and (<= (length its) (length steps)) (equal? its (take steps (length its)))))
      its))
  (cond [(null? found) (values #f #f)]
        [else
         (define its (argmax length found))
         (define way (drop steps (length its)))
         (values (apply build-path its) (and (pair? way) (path->string (apply build-path way))))]))
;; Gives proc a grant to write in the added folder that has the path, and the path's name in it.
(define (call-with-writing path proc)
  (define-values (folder name) (added-folder-of path))
  (unless name (raise-user-error (format "\u201C~a\u201D is in none of your folders of notes." (name-of path))))
  (define g (make-grant (list 'folder (string->immutable-string (path->string folder)) 'read-write)))
  (dynamic-wind void (lambda () (proc g name)) (lambda () (revoke-grant! g))))
(define (name-of path) (path->string (file-name-from-path path)))

(define (tell! words) (change-workspace! (message-change (make-message words #:level 'warning))))

(define (add! path)
  (define name (written-path path))
  (cond [(not (and (may-be-granted? (string->path name)) (equal? (string->path name) (simple-form-path name))))
         (tell! (format "\u201C~a\u201D cannot be a folder of notes." name))]
        [else
         (unless (member name (signal-peek kept)) (signal-set! kept (append (signal-peek kept) (list name))))
         (list-them!)
         (define w (signal-peek workspace-signal))
         (unless (panel-in-front? (shown-layout w) 'folders) (run-from-window! (active-view w) 'show-panel 'folders))]))
(define (remove! path)
  (signal-set! kept (remove path (signal-peek kept)))
  (signal-set! whole (remove path (signal-peek whole)))
  (define g (hash-ref grants path #f))
  (when g (revoke-grant! g))
  (hash-remove! grants path)
  (define w (hash-ref watches path #f))
  (when w (stop-watch! w))
  (hash-remove! watches path)
  (list-them!))

;; What another program adds, deletes or renames in them shows by itself. A folder that cannot be watched, such as one that is not there
;; now, is tried again when they are listed.
(define watches (make-hash))   ; path -> folder-watch
(define (watch! path)
  (unless (hash-has-key? watches path)
    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a is not watched: ~a" path (exn-message e)))])
      (hash-set! watches path
                 (watch-folder path (lambda (changes)
                                      (call-soon (if (andmap (lambda (c) (eq? (file-change-kind c) 'modified)) changes) written! list-them!))))))))
(define writes (signal 0))
(define (written!) (signal-set! writes (add1 (signal-peek writes))))
(define (notes-written) (signal-ref writes))

;; ---- what is in them --------------------------------------------------------------------------------

(define items (signal '() #:equal? eq?))
(define listed (hash))         ; path -> the grant that is its row's value, of every file
(define notes (hash))          ; the same of the notes
(define with-tasks (hash))     ; of the notes and the files that a part knows the tasks of
(define (index-of items)
  (for/fold ([found (hash)]) ([i (in-list items)])
    (define v (panel-item-value i))
    (define with-it (if (grant-for? 'file v) (hash-set found (request-path v) v) found))
    (for/fold ([found with-it]) ([(path g) (in-hash (index-of (panel-item-children i)))]) (hash-set found path g))))

(define (folders-in items)
  (append* (for/list ([i (in-list items)] #:when (grant-for? 'folder (panel-item-value i))) (cons (panel-item-value i) (folders-in (panel-item-children i))))))

(define asked 0)               ; how often: an answer to an earlier question is nothing
(define (list-them!)
  (set! asked (add1 asked))
  (define this asked)
  (for-each watch! (signal-peek kept))
  (define (answered new)
    (unless (and (list? new) (andmap panel-item? new)) (raise-argument-error 'folders "(listof panel-item?)" new))
    (call-soon (lambda () (when (= this asked) (show! new)))))
  ;; What went wrong is reported by the kernel, with the part's name.
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the folders of notes were not listed: ~a" (exn-message e)))])
    ((service-ref 'folders (context-scope (make-context (signal-peek workspace-signal) #:source 'menu)))
     (map grant-of (signal-peek kept)) (for/list ([path (in-list (signal-peek kept))] #:when (member path (signal-peek whole))) (grant-of path))
     (append note-endings (task-endings))
     (kernels-own answered)))
  (void))
(define waiting '())           ; for the first list
(define listed? #f)
(define (show! new)
  (set! listed (index-of new))
  (set! notes (for/hash ([(path g) (in-hash listed)] #:when (note-name? path)) (values path g)))
  (sort-out-tasks!)
  (signal-set! items new)
  (set! listed? #t)
  (define those (reverse waiting))
  (set! waiting '())
  (for ([again (in-list those)]) (again))
  (read-tags!))
(define (sort-out-tasks!)
  (set! with-tasks (for/hash ([(path g) (in-hash listed)] #:when (or (note-name? path) (task-format-of (string->path path)))) (values path g))))
(define (call-with-notes! proc #:tasks? [tasks? #f])
  (define its (if tasks? with-tasks notes))
  (cond [listed? (proc (map (lambda (path) (hash-ref its path)) (sort (hash-keys its) string<? #:key string-foldcase)))]
        [else (set! waiting (cons (lambda () (call-with-notes! proc #:tasks? tasks?)) waiting))
              (note-items #f)])
  (void))
(define (listed-notes) (signal-ref items) notes)
(define (listed-task-files) (list-from-now-on!) (signal-ref items) with-tasks)       ; asked by what shows them, which has to know when a part brings another kind
(define (any-notes-folder?) (pair? (signal-peek kept)))
(define (all-notes-folders) (map string->path (signal-peek kept)))
(define (first-notes-folder) (and (any-notes-folder?) (string->path (first (signal-peek kept)))))

;; They are listed when the panel first shows, or another that has what is in them, and again when another part provides the service, when something in them was added or deleted,
;; and, as not every disk says so, when a note that is not among them has been saved.
;; Also when a part that knows the tasks of a kind of file came or went.
(define provider (following (lambda (chain) (cons (provider-of 'folders chain) (task-formats))) active-view))
(define listing? #f)
(define tag-rows (signal '() #:equal? eq?))
(define tags-asked 0)
(define (read-tags!)
  (set! tags-asked (add1 tags-asked))
  (define this tags-asked)
  (call-with-notes!
   (lambda (files)
     (with-note-texts!
      files
      (lambda (notes _left)
        (define by (make-hash))
        (for ([n (in-list notes)])
          (define g (note-text-file n))
          (for ([tag (in-list (tags-in (note-text-text n)))])
            (hash-update! by (string-foldcase tag) (lambda (had) (cons (cons tag g) had)) '())))
        (for/list ([key (in-list (sort (hash-keys by) string<?))])
          (define rows (reverse (hash-ref by key)))
          (define name (caar rows))
          (panel-item (string-append "#" key) (list (string-append "#" name)) #f
                      (for/list ([row (in-list (sort rows string<? #:key (lambda (r) (request-path (cdr r)))))])
                        (define g (cdr row))
                        (panel-item (list key (request-path g)) (list (name-of (string->path (request-path g)))) g '() #f))
                      #f)))
      (lambda (rows) (when (= this tags-asked) (signal-set! tag-rows rows)))))))
(define (recent-rows)
  (void (listed-notes))
  (for/list ([p (in-list (signal-ref recent-files))]
             #:when (hash-has-key? notes (path->string p)))
    (panel-item (list 'recent (path->string p)) (list (name-of p) "Recent") (hash-ref notes (path->string p)) '() #f)))
(define (list-from-now-on!)
  (unless listing?
    (set! listing? #t)
    (call-soon (lambda ()
                 (list-them!)
                 (void (signal-observe! provider (lambda (_) (call-soon list-them!)))
                       (signal-observe! open-files (lambda (paths) (when (ormap missing? paths) (call-soon list-them!))))
                       (signal-observe! writes (lambda (_) (call-soon read-tags!))))))))
(define (note-items _ctx)
  (list-from-now-on!)
  (define folders (signal-ref items))
  (cond [(null? folders) folders]
        [else
         (define recent (recent-rows))
         (append (if (null? recent) '() (list (panel-item 'recent (list "Recent") #f recent #t)))
                 (list (panel-item 'folders (list "Folders") #f folders #t)
                       (panel-item 'tags (list "Tags") #f (signal-ref tag-rows) #t)))]))
(define open-files
  (computed (lambda ()
              (for*/list ([r (in-hash-values (workspace-documents (signal-ref workspace-signal)))]
                          [path (in-value (document-record-source r))] #:when (path? path))
                (path->string path)))
            #:equal? equal?))
(define (missing? path)
  (and (not (hash-has-key? listed path)) (let-values ([(folder _way) (added-folder-of path)]) (and folder #t))))

;; The row of the file in front.
(define (note-in-front ctx)
  (define record (context-record ctx))
  (define path (and record (document-record-source record)))
  (signal-ref items)
  (and (path? path) (hash-ref listed (path->string path) #f)))

;; ---- the commands -----------------------------------------------------------------------------------

(define (file-here? v) (and (grant-for? 'file v) (grant-live? v)))
(define (note? v) (and (file-here? v) (note-name? (request-path v))))
(define-presentation-type listed-file
  #:contract file-here? #:parent 'file-to-read #:noun "file"
  #:doc "A file in one of the folders that the person added: a grant to read it.")
(define-presentation-type note-file
  #:contract note? #:parent 'listed-file #:noun "note" #:default 'open-note
  #:doc "A note in one of the folders that the person added: a grant to read it.")
(define-presentation-type other-file
  #:contract (lambda (v) (and (file-here? v) (not (note? v)))) #:parent 'listed-file #:noun "file" #:default 'open-listed-file
  #:doc "A file that is no note, in one of the folders that the person added: a grant to read it.")
(define-presentation-type folder-with-notes
  #:contract (lambda (v) (and (grant-for? 'folder v) (grant-live? v) (let-values ([(folder _way) (added-folder-of (request-path v))]) (and folder #t))))
  #:parent 'folder-to-read #:noun "folder for the note" #:candidates (lambda (_ctx) (folders-in (signal-peek items)))
  #:doc "A folder that the person added, or one inside it: a grant to read it.")
(define-presentation-type notes-folder
  #:contract (lambda (v) (and (added? v) (grant-live? v))) #:parent 'folder-with-notes #:noun "folder of notes"
  #:doc "A folder that the person added: a grant to read it.")

;; A command runs on the kernel's loop, and the window's thread does what concerns the window.
(define-command (add-notes-folder)
  #:title "Add Notes &Folder\u2026" #:help "Shows the notes of a folder you pick, beside the documents." #:repeatable? #f
  (call-soon (lambda ()
               (choose-file #f 'folder (lambda (paths) (when paths (for-each add! paths))) #:title "Choose a Folder of Notes"))))

(define-command (remove-notes-folder [folder notes-folder-type #:from-subject])
  #:title "Remove Folder from List" #:help "No longer shows this folder. The folder and its notes stay as they are." #:repeatable? #f
  (let ([path (request-path folder)]) (call-soon (lambda () (remove! path)))))

(define-command (refresh-notes)
  #:title "Refresh Notes Folders" #:help "Looks again at what is in your folders of notes."
  #:applies (lambda (_ctx) (pair? (signal-peek kept)))
  (call-soon list-them!))

(define-command (open-note [note note-file-type #:from-subject])
  #:title "Open Note" #:help "Opens the note in a tab." #:repeatable? #f
  ;; file-facts looks where the grant leads now: not out of the folder by a link, and not to what is Rackmac's own
  (if (file-facts note)
      (let ([path (request-path note)]) (call-soon (lambda () (void (open-file! path)))))
      (raise-user-error (format "\u201C~a\u201D is not there any more." (file-name-from-path (request-path note))))))

;; The added folder that the command would act on.
(define (added-in ctx)
  (define s (context-subject ctx))
  (define chosen (or (subject-focus s) (let ([all (subject-selection s)]) (and (pair? all) (null? (rest all)) (first all)))))
  (define v (if (presented? chosen) (presented-value chosen) chosen))
  (and (added? v) (request-path v)))
(define (whole? path) (and path (member path (signal-peek whole)) #t))
(define-command (show-all-files [folder notes-folder-type #:from-subject])
  #:title "Show All Files" #:help "Shows every file in this folder, and not only the notes." #:repeatable? #f
  #:applies (lambda (ctx) (not (whole? (added-in ctx))))
  (let ([path (request-path folder)])
    (call-soon (lambda ()
                 (unless (whole? path) (signal-set! whole (cons path (signal-peek whole))))
                 (list-them!)))))
(define-command (show-only-notes [folder notes-folder-type #:from-subject])
  #:title "Show Only Notes" #:help "Shows the notes in this folder, and no other files." #:repeatable? #f
  #:applies (lambda (ctx) (whole? (added-in ctx)))
  (let ([path (request-path folder)])
    (call-soon (lambda ()
                 (signal-set! whole (remove path (signal-peek whole)))
                 (list-them!)))))

(define-command (open-listed-file [file other-file-type #:from-subject])
  #:title "Open File" #:help "Opens the file in a tab, or in the program that it is for when Rackmac cannot show it." #:repeatable? #f
  (if (file-facts file)
      (let ([path (string->path (request-path file))]) (call-soon (lambda () (if (shows? path) (void (open-file! path)) (open-outside! path)))))
      (raise-user-error (format "\u201C~a\u201D is not there any more." (file-name-from-path (request-path file))))))
;; By its name, or as a text when it starts like one.
(define (shows? path)
  (or (named-kind? path)
      (with-handlers ([exn:fail? (lambda (_) #t)])       ; opening it says why it cannot be read
        (define start (call-with-input-file path (lambda (in) (read-bytes 8000 in))))
        (or (eof-object? start) (not (regexp-match? #rx#"\0" start))))))

(define-command (show-in-folder [file listed-file-type #:from-subject])
  #:title (case (system-type) [(macosx) "Show in Finder"] [(windows) "Show in File Explorer"] [else "Show in Files"])
  #:help "Shows where the file is on this computer." #:repeatable? #f
  (let ([path (string->path (request-path file))])
    (call-soon (lambda ()
                 (with-handlers ([exn:fail? (lambda (e) (tell! (format "The file was not shown: ~a" (exn-message e))))])
                   (unless (file-exists? path) (raise-user-error (format "\u201C~a\u201D is not there any more." (name-of path))))
                   (reveal! path))))))
(define-command (copy-path [file listed-file-type #:from-subject])
  #:title "Copy Path" #:help "Copies where the file is, with all its folders, to paste somewhere else." #:repeatable? #f
  (let ([path (request-path file)]) (call-soon (lambda () (set-clipboard-text! path)))))

;; ---- making, renaming and deleting ------------------------------------------------------------------

(define (check-name name) (let ([problem (problem-with-name name)]) (when problem (raise-user-error problem))))
(define (taken? path) (or (file-exists? path) (directory-exists? path) (link-exists? path)))
(define (check-free path) (when (taken? path) (raise-user-error (format "There is already something named \u201C~a\u201D here." (name-of path)))))
;; With an ending that the panel lists: the one typed, or else this one.
(define (with-ending typed ending)
  (define name (string-trim typed))
  (if (note-name? name) name (string-append name ending)))

;; On the window's thread. What goes wrong, as when the disk is full, is said and changes nothing here.
(define (try! what thunk)
  (call-soon (lambda ()
               (with-handlers ([exn:fail? (lambda (e) (tell! (format "~a: ~a" what (exn-message e))))]) (thunk))
               (list-them!))))

(define-command (new-note [folder folder-with-notes-type #:from-subject] [name string-type #:prompt "Name of the note"])
  #:title "New No&te\u2026" #:help "Makes a note in a folder of notes, with the name you type, and opens it." #:repeatable? #f
  #:applies (lambda (_ctx) (pair? (signal-peek kept)))
  (let ()
    (check-name (string-trim name))
    (define full (with-ending name ".md"))
    (check-name full)
    (define path (build-path (request-path folder) full))
    (check-free path)
    (try! "The note was not made"
          (lambda ()
            (call-with-writing path (lambda (g way) (check-free path) (file-write! (folder-file g way) #"")))
            (void (open-file! path))))))

(define trash-name (if (eq? (system-type) 'windows) "Recycle Bin" "Trash"))
(define-command (delete-note [note note-file-type #:from-subject])
  #:title "Delete Note\u2026" #:help (format "Moves the note to the ~a, after asking." trash-name) #:repeatable? #f
  (let ([path (string->path (request-path note))]) (call-soon (lambda () (ask-to-delete! path)))))
(define-command (delete-file-here [file other-file-type #:from-subject])
  #:title "Delete File\u2026" #:help (format "Moves the file to the ~a, after asking." trash-name) #:repeatable? #f
  (let ([path (string->path (request-path file))]) (call-soon (lambda () (ask-to-delete! path)))))
(define (ask-to-delete! path)
  (define not-deleted (format "The ~a was not deleted" (if (note-name? (path->string path)) "note" "file")))
  (define name (name-of path))
  (define (unsaved?) (let ([view (view-of-file path)]) (and view (signal-peek (document-unsaved (document-set-ref files view))))))
  ;; no-door: what to do when the door cannot. What goes wrong once the file is gone is no reason to delete it another way.
  (define (delete-with! door! no-door)
    (define view (view-of-file path))   ; while the file is there to be compared
    (define failed
      (with-handlers ([exn:fail? values]) (call-with-writing path (lambda (g way) (door! (folder-file g way)))) #f))
    (cond [failed (no-door failed)]
          [view (give-up-file! view)]))
  (define (delete-for-good!) (try! not-deleted (lambda () (delete-with! file-delete! raise))))
  (define (ask question detail on-yes)
    (ask-choice #f question '("Delete" "Cancel") (lambda (answer) (when (eqv? answer 0) (on-yes))) #:detail detail #:default 1))
  (define lost (if (unsaved?) " The changes in it that you have not saved are lost." ""))
  (ask (format "Delete \u201C~a\u201D?" name) (format "It goes to the ~a.~a" trash-name lost)
       (lambda ()
         (try! not-deleted
               (lambda ()
                 (unless (file-exists? path) (raise-user-error (format "\u201C~a\u201D is not there any more." name)))
                 (define (no-trash e)
                   (log-warning "rackmac: ~a was not moved to the trash: ~a" path (exn-message e))
                   (ask (format "\u201C~a\u201D cannot be moved to the ~a. Delete it for good?" name trash-name) "It cannot be brought back." delete-for-good!))
                 (delete-with! file-trash! no-trash))))))

(define-command (show-library)
  #:title "Show &Library" #:help "Shows the Library beside the documents, or hides it." #:repeatable? #f
  (let ([view (active-view (context-workspace ctx))])
    (call-soon (lambda () (void (run-from-window! view 'show-panel 'folders))))))

(void
 (register! 'menu-item 'new-note (menu-item 'new-note 'file 20 5))
 (register! 'menu-item 'add-notes-folder (menu-item 'add-notes-folder 'file 20 10))
 (register! 'menu-item 'show-library (menu-item 'show-library 'view 20 5))
 (register! 'menu-item 'refresh-notes (menu-item 'refresh-notes 'view 20 20))
 (register! 'key-binding (key-chord "Mod+Alt+S") (invocation-template 'show-library '()))
 (register! 'panel 'folders
            (panel "Notes" 'sidebar note-items #:activate-on 'click #:current note-in-front #:renames '(rename-note rename-file)
                   #:type (lambda (v) (cond [(note? v) 'note-file] [(grant-for? 'file v) 'other-file] [(added? v) 'notes-folder] [(grant-for? 'folder v) 'folder-with-notes] [else #f]))
                   #:empty "No folder yet. Choose File > Add Notes Folder.")))
