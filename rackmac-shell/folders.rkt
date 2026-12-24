#lang racket/base
;; Folders of notes in a panel (docs/SERVICES.md §7.7). A person adds a folder by picking it in the system's dialog, and that is their
;; approval: the service `folders`, whose provider is a part, is given a grant to read that folder and nothing else, and answers with
;; the rows. A row's value is again a grant, for the one file or folder, so any command that takes a file takes a row.
;;
;; The paths are kept for the next start, and each start makes new grants of them. Taking a folder away ends its grant, and with
;; it those of its rows.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/main.rkt" call-soon choose-file computed setting signal signal-observe! signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-facts) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "entries.rkt" "files.rkt" "menus.rkt" "panel.rkt" "panels.rkt" "registry-changes.rkt" "workspace.rkt")
(provide add-notes-folder remove-notes-folder refresh-notes open-note)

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

;; As a grant writes it: complete, and with no slash at the end.
(define (written path) (path->string (apply build-path (explode-path (simple-form-path path)))))
(define (tell! words) (change-workspace! (message-change (make-message words #:level 'warning))))

(define (add! path)
  (define name (written path))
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
  (list-them!))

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
  (define (answered new)
    (unless (and (list? new) (andmap panel-item? new)) (raise-argument-error 'folders "(listof panel-item?)" new))
    (call-soon (lambda () (when (= this asked) (show! new)))))
  ;; What went wrong is reported by the kernel, with the part's name.
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the folders of notes were not listed: ~a" (exn-message e)))])
    ((service-ref 'folders (context-scope (make-context (signal-peek workspace-signal) #:source 'menu)))
     (map grant-of (signal-peek kept)) (kernels-own answered)))
  (void))
(define (show! new)
  (set! notes (index-of new))
  (signal-set! items new))

;; They are listed when the panel first shows, and again when another part provides the service or a note that is not among them has
;; been saved.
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
  (and (not (hash-has-key? notes path))
       (for/or ([folder (in-list (signal-peek kept))]) (string-prefix? path (path->string (path->directory-path folder))))))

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
(define-presentation-type notes-folder
  #:contract (lambda (v) (and (added? v) (grant-live? v))) #:parent 'folder-to-read #:noun "folder of notes"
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

(void
 (register! 'menu-item 'add-notes-folder (menu-item 'add-notes-folder 'file 20 10))
 (register! 'menu-item 'refresh-notes (menu-item 'refresh-notes 'view 20 20))
 (register! 'panel 'folders
            (panel "Notes" 'sidebar note-items #:activate-on 'click #:current note-in-front
                   #:type (lambda (v) (cond [(grant-for? 'file v) 'note-file] [(added? v) 'notes-folder] [(grant-for? 'folder v) 'folder-to-read] [else #f]))
                   #:empty "No folder yet. Choose File > Add Notes Folder.")))
