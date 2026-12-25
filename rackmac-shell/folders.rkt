#lang racket/base
;; Folders of notes in a panel (docs/SERVICES.md §7.7). A person adds a folder by picking it in the system's dialog, and that is their
;; approval: the service `folders`, whose provider is a part, is given a grant to read that folder and nothing else, and answers with
;; the rows. A row's value is again a grant, for the one file or folder, so any command that takes a file takes a row.
;;
;; Making, renaming and deleting a note is the window's own work, by commands. Each run has a grant to write in the one added folder that the
;; note is in, which ends with the run, and the doors refuse what leads out of it.
;;
;; The paths are kept for the next start, and each start makes new grants of them. Taking a folder away ends its grant, and with
;; it those of its rows.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon choose-file computed document-unsaved document-set-ref setting signal signal-observe! signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/text.rkt" apply-edits edit)
         (only-in "../rally/rally/platform/files.rkt" file-change-kind stop-watch! watch-folder)
         "../rackmac-kernel/main.rkt"
         (only-in "../rackmac-kernel/part/kernel.rkt" file-delete! file-facts file-read file-trash! file-write! folder-file folder-rename!) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "entries.rkt" "file-names.rkt" "files.rkt" "menus.rkt" "note-links.rkt" "note-texts.rkt" "panel.rkt" "panels.rkt" "picked.rkt" "registry-changes.rkt" "workspace.rkt")
(provide (contract-out
          ;; proc: is given a grant to read each note, by the names of their files, on the window's thread, once the folders were listed.
          [call-with-notes! (-> (-> (listof grant?) any) void?)]
          [listed-notes (-> hash?)]                    ; path -> grant, as they were listed last; a signal's value
          [any-notes-folder? (-> boolean?)])
         add-notes-folder remove-notes-folder refresh-notes open-note new-note rename-note delete-note)

;; (list-notes folders answer): it calls answer with the rows, from any thread, once it has looked.
(define slot-doc "Lists the notes in the folders that a person added.")
(void
 (register! 'service-slot 'folders
            (make-service-slot 'folders (-> (listof grant?) (-> (listof panel-item?) any) any) #f #:deadline 200 #:doc slot-doc)
            #:doc slot-doc)
 (register! 'setting 'services.folders
            (make-setting-spec 'services.folders symbol? 'default #:doc "Which provider the service folders uses.")))

;; ---- the folders ------------------------------------------------------------------------------------

(define kept (setting 'notes-folders '() #:contract (listof string?)))   ; their paths, in the order they were added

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
         (unless (panel-in-front? (shown-layout w) 'folders) (run! (active-view w) 'show-panel 'folders))]))
(define (remove! path)
  (signal-set! kept (remove path (signal-peek kept)))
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
                                      (unless (andmap (lambda (c) (eq? (file-change-kind c) 'modified)) changes) (call-soon list-them!))))))))

;; ---- what is in them --------------------------------------------------------------------------------

(define items (signal '() #:equal? eq?))
(define notes (hash))          ; path -> the grant that is its row's value
(define (index-of items)
  (for/fold ([found (hash)]) ([i (in-list items)])
    (define v (panel-item-value i))
    (define with-it (if (grant-for? 'file v) (hash-set found (request-path v) v) found))
    (for/fold ([found with-it]) ([(path g) (in-hash (index-of (panel-item-children i)))]) (hash-set found path g))))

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
     (map grant-of (signal-peek kept)) (kernels-own answered)))
  (void))
(define waiting '())           ; for the first list
(define listed? #f)
(define (show! new)
  (set! notes (index-of new))
  (signal-set! items new)
  (set! listed? #t)
  (define those (reverse waiting))
  (set! waiting '())
  (for ([proc (in-list those)]) (call-with-notes! proc)))
(define (call-with-notes! proc)
  (cond [listed? (proc (map (lambda (path) (hash-ref notes path)) (sort (hash-keys notes) string<? #:key string-foldcase)))]
        [else (set! waiting (cons proc waiting))
              (note-items #f)])
  (void))
(define (listed-notes) (signal-ref items) notes)
(define (any-notes-folder?) (pair? (signal-peek kept)))

;; They are listed when the panel first shows, and again when another part provides the service, when something in them was added or deleted,
;; and, as not every disk says so, when a note that is not among them has been saved.
(define provider (following (lambda (chain) (provider-of 'folders chain)) active-view))
(define listing? #f)
(define (note-items _ctx)
  (unless listing?
    (set! listing? #t)
    (call-soon (lambda ()
                 (list-them!)
                 (void (signal-observe! provider (lambda (_) (call-soon list-them!)))
                       (signal-observe! open-files (lambda (paths) (when (ormap missing? paths) (call-soon list-them!))))))))
  (signal-ref items))
(define open-files
  (computed (lambda ()
              (for*/list ([r (in-hash-values (workspace-documents (signal-ref workspace-signal)))]
                          [path (in-value (document-record-source r))] #:when (path? path))
                (path->string path)))
            #:equal? equal?))
(define (missing? path)
  (and (not (hash-has-key? notes path)) (let-values ([(folder _way) (added-folder-of path)]) (and folder #t))))

;; The row of the note in front.
(define (note-in-front ctx)
  (define record (context-record ctx))
  (define path (and record (document-record-source record)))
  (signal-ref items)
  (and (path? path) (hash-ref notes (path->string path) #f)))

;; ---- the commands -----------------------------------------------------------------------------------

(define-presentation-type note-file
  #:contract (lambda (v) (and (grant-for? 'file v) (grant-live? v))) #:parent 'file-to-read #:noun "note" #:default 'open-note
  #:doc "A note in one of the folders that the person added: a grant to read it.")
(define-presentation-type folder-with-notes
  #:contract (lambda (v) (and (grant-for? 'folder v) (grant-live? v) (let-values ([(folder _way) (added-folder-of (request-path v))]) (and folder #t))))
  #:parent 'folder-to-read #:noun "folder for the note" #:candidates (lambda (_ctx) (map grant-of (signal-peek kept)))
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

;; ---- making, renaming and deleting ------------------------------------------------------------------

(define (check-name name) (let ([problem (problem-with-name name)]) (when problem (raise-user-error problem))))
(define (taken? path) (or (file-exists? path) (directory-exists? path) (link-exists? path)))
(define (check-free path) (when (taken? path) (raise-user-error (format "There is already something named \u201C~a\u201D here." (name-of path)))))
;; With an ending that the panel lists: the one typed, or else this one.
(define (with-ending typed ending)
  (define name (string-trim typed))
  (if (regexp-match? #px"(?i:[.](?:md|markdown|txt))$" name) name (string-append name ending)))
(define (ending-of path) (let ([e (path-get-extension path)]) (if e (bytes->string/utf-8 e #\?) "")))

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

(define (name-now ctx)
  (define it (subject-focus (context-subject ctx)))
  (define chosen (or it (let ([all (subject-selection (context-subject ctx))]) (and (pair? all) (first all)))))
  (define v (if (presented? chosen) (presented-value chosen) chosen))
  (and (grant-for? 'file v) (path->string (path-replace-extension (name-of (request-path v)) #""))))
(define-command (rename-note [note note-file-type #:from-subject] [name string-type #:prompt "New name" #:default name-now])
  #:title "Rename Note\u2026" #:help "Gives the note another name, in the same folder. If it is open it stays open as it is." #:repeatable? #f
  (let ()
    (define old (string->path (request-path note)))
    (check-name (string-trim name))
    (define full (with-ending name (ending-of old)))
    (check-name full)
    (define new (build-path (path-only old) full))
    (unless (equal? old new)
      ;; the door takes other capitals for the same name, where the disk does
      (unless (string=? (string-foldcase (name-of old)) (string-foldcase full)) (check-free new))
      (call-soon (lambda () (ask-about-links! old new))))))

;; Links to the note would lead nowhere, also those in the note itself.
(define (ask-about-links! old new)
  (define (with-links notes left-out) (cons left-out (for/list ([n (in-list notes)] #:when (pair? (links-to old (note-text-links n)))) n)))
  (define (ask answer)
    (define-values (left-out linking) (values (car answer) (cdr answer)))
    (define n (length linking))
    (cond
      [(zero? n) (rename! old new '())]
      [else
       (ask-choice #f (format "Change the links to \u201C~a\u201D too?" (name-of old))
                   '("Change Links" "Leave Links" "Cancel")
                   (lambda (answer) (case answer [(0) (rename! old new linking)] [(1) (rename! old new '())] [else (void)]))
                   #:detail (format "~a to it. Links that are left lead nowhere once it is named \u201C~a\u201D.~a" (if (= n 1) "1 note links" (format "~a notes link" n)) (name-of new)
                                    (case left-out [(0) ""] [(1) " 1 note could not be looked at."] [else (format " ~a notes could not be looked at." left-out)]))
                   #:default 0)]))
  (call-with-notes! (lambda (files) (with-note-texts! files with-links ask))))
(define (links-to path links) (filter (lambda (l) (same-file? (note-link-path l) path)) links))

(define (rename! old new linking)
  (try! "The note was not renamed"
        (lambda ()
          (define view (view-of-file old))
          (call-with-writing old
            (lambda (g way)
              (define-values (base _name _dir?) (split-path way))
              (folder-rename! g way (path->string (if (path? base) (build-path base (name-of new)) (string->path (name-of new)))))))
          (when view (file-renamed! view new))
          (unless (null? linking)
            (define changed (for/sum ([n (in-list linking)]) (if (change-links! (note-text-path n) old new) 1 0)))
            (when (positive? changed)
              (change-workspace! (message-change (make-message (format "The links in ~a were changed." (if (= changed 1) "1 note" (format "~a notes" changed)))))))))))

;; The text is looked at again, since it may have changed while the person was asked. In a note that is open the change is a step of Undo, and is saved
;; when the person saves it; any other is written at once. Whether it was done.
(define (change-links! path old new)
  (define its (if (same-file? path old) new path))
  (define (edits text) (for/list ([l (in-list (sort (links-to old (links-in text its)) < #:key note-link-from))]) (renamed-link text l (name-of new))))
  (with-handlers ([exn:fail? (lambda (e) (tell! (format "The links in \u201C~a\u201D were not changed: ~a" (name-of its) (exn-message e))) #f)])
    (define shown (open-text its))
    (cond
      [shown (define view (view-of-file its))
             (define outcome (run! view 'replace-text (edits shown)))
             (unless (eq? outcome 'done) (error "it cannot be changed now"))]
      [else (call-with-writing its
              (lambda (g way)
                (define file (folder-file g way))
                (define text (bytes->string/utf-8 (file-read file)))
                (file-write! file (string->bytes/utf-8 (apply-edits text (map (lambda (e) (apply edit e)) (edits text)))))))])
    #t))

(define trash-name (if (eq? (system-type) 'windows) "Recycle Bin" "Trash"))
(define-command (delete-note [note note-file-type #:from-subject])
  #:title "Delete Note\u2026" #:help (format "Moves the note to the ~a, after asking." trash-name) #:repeatable? #f
  (let ([path (string->path (request-path note))]) (call-soon (lambda () (ask-to-delete! path)))))
(define (ask-to-delete! path)
  (define name (name-of path))
  (define (unsaved?) (let ([view (view-of-file path)]) (and view (signal-peek (document-unsaved (document-set-ref files view))))))
  ;; no-door: what to do when the door cannot. What goes wrong once the file is gone is no reason to delete it another way.
  (define (delete-with! door! no-door)
    (define view (view-of-file path))   ; while the file is there to be compared
    (define failed
      (with-handlers ([exn:fail? values]) (call-with-writing path (lambda (g way) (door! (folder-file g way)))) #f))
    (cond [failed (no-door failed)]
          [view (give-up-file! view)]))
  (define (delete-for-good!) (try! "The note was not deleted" (lambda () (delete-with! file-delete! raise))))
  (define (ask question detail on-yes)
    (ask-choice #f question '("Delete" "Cancel") (lambda (answer) (when (eqv? answer 0) (on-yes))) #:detail detail #:default 1))
  (define lost (if (unsaved?) " The changes in it that you have not saved are lost." ""))
  (ask (format "Delete \u201C~a\u201D?" name) (format "It goes to the ~a.~a" trash-name lost)
       (lambda ()
         (try! "The note was not deleted"
               (lambda ()
                 (unless (file-exists? path) (raise-user-error (format "\u201C~a\u201D is not there any more." name)))
                 (define (no-trash e)
                   (log-warning "rackmac: ~a was not moved to the trash: ~a" path (exn-message e))
                   (ask (format "\u201C~a\u201D cannot be moved to the ~a. Delete it for good?" name trash-name) "It cannot be brought back." delete-for-good!))
                 (delete-with! file-trash! no-trash))))))

(void
 (register! 'menu-item 'new-note (menu-item 'new-note 'file 20 5))
 (register! 'menu-item 'add-notes-folder (menu-item 'add-notes-folder 'file 20 10))
 (register! 'menu-item 'refresh-notes (menu-item 'refresh-notes 'view 20 20))
 (register! 'panel 'folders
            (panel "Notes" 'sidebar note-items #:activate-on 'click #:current note-in-front
                   #:type (lambda (v) (cond [(grant-for? 'file v) 'note-file] [(added? v) 'notes-folder] [(grant-for? 'folder v) 'folder-with-notes] [else #f]))
                   #:empty "No folder yet. Choose File > Add Notes Folder.")))
