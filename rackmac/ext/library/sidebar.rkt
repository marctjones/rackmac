#lang racket/base
;; The Library sidebar's model and actions (#273 lib-sidebar; the old UI design §2.1 (git history)): its settings, the
;; folder tree as data, what a row is labelled, which row the right-click actions act on, and the actions
;; themselves (New Note Here, New Folder, Rename, Move to Trash, Reveal, Copy Path), plus View > Show
;; Library (⌥⌘S). GUI-free: the sidebar itself is a Rally element (ui/sidebar.rkt), which the window
;; shell places beside the documents through rackmac/sidebar-slot.rkt.
;;
;; The actions that need a name declare it as an argument (ask-text), so the palette asks for it before
;; they run (rackmac#758); the one that needs a yes or no asks through the host (host.rkt's
;; ask-choice/modal). Both are parameters or arguments, so tests answer them without a window.
(require racket/class racket/list racket/path racket/file racket/string racket/contract/base
         "folders.rkt" "recents.rkt"
         (only-in "../../host.rkt" ask-choice/modal set-clipboard-text!)
         (only-in "../../sidebar-slot.rkt" sidebar-shown? set-sidebar-shown! focus-sidebar! sidebar-registered?)
         "../../command.rkt" "../../editor.rkt" "../../hook.rkt"
         "../../settings.rkt" "../../platform.rkt" "../../context-menu.rkt")
(provide library-tree-extensions folder-children library-row-label modified-path? path-key base-name
         library-context-groups library-target set-library-target!
         confirm-delete-permanently? move-to-trash-runner trash-argv
         empty-library-text library-changed!)

;; ---- settings -----------------------------------------------------------------------------

(define-setting show-library
  #:contract boolean? #:default #t
  #:doc "Show the Library sidebar beside your documents."
  #:category "Library")

(define-setting library-width
  #:contract (lambda (v) (and (exact-integer? v) (<= 160 v 480))) #:default 240
  #:doc "The width of the Library sidebar, in points."
  #:category "Library")

(define-setting library-collapsed-sections
  #:contract (lambda (v) (and (list? v) (andmap symbol? v))) #:default '()
  #:doc "Library sections you have collapsed (recent, folders, tags, outline, linked-from)."
  #:category "Library")

(define-setting library-show-all-files
  #:contract boolean? #:default #f
  #:doc "Show every file in Library folders, not only notes, text and code."
  #:category "Library")

;; ---- the folder tree, as data -------------------------------------------------------------

;; The file kinds the Folders tree shows (the old UI design §2.1 (git history)); a setting shows all files.
(define library-tree-extensions '(#".md" #".markdown" #".txt" #".rkt" #".py" #".json" #".yaml" #".csv"))

(define (hidden-name? name) (regexp-match? #rx"^[.]" name))

;; A folder's subfolders and shown files, each sorted by name without regard to case. Hidden
;; (dot) entries and the same skip-list Quick Open uses (.git, node_modules...) never show; an
;; unreadable folder (permissions, an unmounted share) simply has no children.
(define (folder-children dir #:all? [all? (setting-ref 'library-show-all-files)])
  (define names
    (with-handlers ([exn:fail:filesystem? (lambda (e) '())])
      (map path->string (directory-list dir))))
  (define (full n) (build-path dir n))
  (define visible (filter (lambda (n) (not (or (hidden-name? n) (member n skip-library-dirs)))) names))
  (define (by-name l) (sort l string-ci<?))
  (values (map full (by-name (filter (lambda (n) (directory-exists? (full n))) visible)))
          (map full (by-name (filter (lambda (n)
                                       (and (file-exists? (full n))
                                            (or all? (member (path-get-extension n) library-tree-extensions))))
                                     visible)))))

(define (path-key p) (path->string (simplify-path (path->complete-path p))))
(define (base-name p) (path->string (file-name-from-path p)))

;; A row's label: the file's name, with "• " in front while an open document for it has unsaved
;; changes, as the tabs and the window title do.
(define (modified-path? p)
  (define b (find-buffer-by-path (simplify-path (path->complete-path p))))
  (and b (send b is-modified?)))
(define (library-row-label p) (string-append (if (modified-path? p) "• " "") (base-name p)))

(define empty-library-text
  "No folders yet. Add the folder where you keep your notes (OneDrive and SharePoint folders work).")

;; ---- what the right-click actions act on --------------------------------------------------
;; The row last selected or right-clicked in the sidebar: (list kind path) with kind 'file,
;; 'folder or 'root (a Library folder itself), or #f.
(define target #f)
(define (library-target) target)
(define (set-library-target! t) (set! target t))
;; The target a command reads is the one when it started (add-start-capturer!, A7): a refresh while the palette
;; asks for a name (the window coming back to the front runs refresh-all!) moves `target` to the open document.
(add-start-capturer! 'library-target (lambda () target))
(define (the-target) (started-value 'library-target))
(define (target-kind) (let ([t (the-target)]) (and t (car t))))
(define (target-path) (let ([t (the-target)]) (and t (cadr t))))
(define (target-folder)                   ; a file's actions that need a folder use its folder
  (case (target-kind)
    [(folder root) (target-path)]
    [(file) (path->string (path-only (target-path)))]
    [else #f]))
(define (target-on-disk?) (and (the-target) (or (file-exists? (target-path)) (directory-exists? (target-path)))))

;; Dialogs that ask something are parameters (docs/DEVELOPMENT.md), so tests answer them.

(define confirm-delete-permanently?
  (make-parameter
   (lambda (name)
     (eqv? 0 (ask-choice/modal (format "Rackmac could not move \"~a\" to the Trash. Delete it permanently?" name)
                               '("Delete" "Cancel")
                               #:detail "This cannot be undone." #:default 1)))))

;; The OS calls here (and Reveal's) belong in rally-platform's files service: tech-debt rackmac#800.
;; macOS: the Finder moves the item to the Trash (so it can be put back). The path is passed as
;; an argument to the script, never spliced into its text.
(define (trash-argv p)
  (list "osascript"
        "-e" "on run argv"
        "-e" "tell application \"Finder\" to delete (POSIX file (item 1 of argv) as alias)"
        "-e" "end run"
        (path->string p)))

;; Returns #t when the item went to the Trash. A parameter so tests never drive the Finder.
(define move-to-trash-runner
  (make-parameter
   (lambda (p)
     (and (mac?)
          (let ([exe (find-executable-path "osascript")])
            (and exe
                 (let-values ([(proc out in err) (apply subprocess #f #f #f exe (cdr (trash-argv p)))])
                   (close-output-port in)
                   (subprocess-wait proc)
                   (close-input-port out) (close-input-port err)
                   (zero? (subprocess-status proc)))))))))

;; Open documents at (or under) `old` follow a rename to `new`.
(define (retarget-buffers! old new)
  (define o (path-key old))
  (for ([b (in-list (all-buffers))] #:when (send b get-path))
    (define bp (path-key (send b get-path)))
    (cond
      [(equal? bp o)
       (send b set-path! (simplify-path (path->complete-path new)))
       (send b set-name! (base-name new))]
      [(string-prefix? bp (string-append o "/"))
       (send b set-path! (build-path new (substring bp (add1 (string-length o)))))])))

(define (unique-child dir base [ext #f])
  (let loop ([n 0])
    (define name (string-append base (if (= n 0) "" (format " ~a" n)) (if ext (string-append "." ext) "")))
    (define p (build-path dir name))
    (if (or (file-exists? p) (directory-exists? p)) (loop (add1 n)) p)))

(define (library-changed!) (run-hook 'library-changed))

(define-command (new-note-here)
  #:when (lambda () (and (target-folder) (directory-exists? (target-folder))))
  #:icon "new"
  #:aliases ("new note in folder" "new note here")
  #:help "Create a new note in the folder chosen in the Library."
  #:title "New Note Here"
  (parameterize ([library-target-folder (target-folder)])
    (run-command 'new-note))
  (library-changed!))

(define-command (new-library-folder
                 [name (ask-text "Name of the new folder"
                                 #:initial (lambda () (let ([parent (target-folder)])
                                                        (if parent (base-name (unique-child parent "New Folder")) "")))
                                 #:describe "a folder name")])
  #:when (lambda () (and (target-folder) (directory-exists? (target-folder))))
  #:icon "book"
  #:aliases ("new folder" "create folder" "add subfolder")
  #:help "Create a folder inside the folder chosen in the Library."
  #:title "New Folder…"
  (define parent (target-folder))
  (define clean (sanitize-name name))
  (cond
    [(not clean) (void)]
    [(let ([p (build-path parent clean)]) (or (directory-exists? p) (file-exists? p)))
     (message "There is already something named \"~a\" there." clean)]
    [else
     (with-handlers ([exn:fail? (lambda (e) (message "Could not create the folder: ~a" (exn-message e)))])
       (make-directory (build-path parent clean))
       (message "Created folder ~a." clean))
     (library-changed!)]))

(define (sanitize-name s)
  (define t (string-trim (regexp-replace* #px"[/:\u0000]" s " ")))
  (and (not (string=? t "")) (not (member t '("." ".."))) t))

(define-command (rename-library-item
                 [name (ask-text "New name" #:initial (lambda () (let ([p (target-path)]) (if p (base-name (string->path p)) "")))
                                 #:describe "a new name")])
  #:when (lambda () (and (memq (target-kind) '(file folder)) (target-on-disk?)))
  #:icon "edit"
  #:aliases ("rename file" "rename folder" "rename note")
  #:help "Rename the file or folder chosen in the Library."
  #:title "Rename…"
  (define kind (target-kind))   ; read now: the rename's buffers-changed refresh clears the target
  (define old (string->path (target-path)))
  (define clean (sanitize-name name))
  (define new (and clean (build-path (path-only old) clean)))
  (cond
    [(or (not new) (equal? (path-key new) (path-key old))) (void)]
    [(or (file-exists? new) (directory-exists? new))
     (message "There is already something named \"~a\" there." clean)]
    [else
     (with-handlers ([exn:fail? (lambda (e) (message "Could not rename: ~a" (exn-message e)))])
       (rename-file-or-directory old new)
       (retarget-buffers! old new)
       (set-library-target! (list kind (path->string new)))
       (message "Renamed to ~a." clean))
     (library-changed!)]))

(define-command (reveal-library-item)
  #:when (lambda () (target-on-disk?))
  #:icon "open"
  #:aliases ("show in finder" "reveal in finder" "show in explorer" "open containing folder")
  #:help "Show the file or folder chosen in the Library in Finder or File Explorer."
  #:title (if (windows?) "Reveal in File Explorer" "Reveal in Finder")
  (define argv (reveal-argv (string->path (target-path))))
  (unless (launch! argv) (message "Could not find ~a to reveal the file." (car argv))))

(define-command (copy-library-path)
  #:when (lambda () (and target #t))
  #:icon "copy"
  #:aliases ("copy file path" "copy folder path")
  #:help "Copy the path of the file or folder chosen in the Library."
  #:title "Copy Path"
  (set-clipboard-text! (target-path))
  (message "Copied path: ~a" (target-path)))

;; The Finder Trash when it works (so the file can be put back); otherwise, after a confirmation
;; naming the file, a permanent delete. A Library folder itself is never trashed from here --
;; Remove Folder… takes it out of the Library and leaves the files alone.
(define-command (trash-library-item)
  #:when (lambda () (and (memq (target-kind) '(file folder)) (target-on-disk?)))
  #:icon "close"
  #:aliases ("delete file" "delete note" "delete folder" "move to trash" "move to recycle bin")
  #:help "Move the file or folder chosen in the Library to the Trash."
  #:title (if (windows?) "Move to Recycle Bin" "Move to Trash")
  (define p (string->path (target-path)))
  (define name (base-name p))
  (define gone?
    (or ((move-to-trash-runner) p)
        (and ((confirm-delete-permanently?) name)
             (with-handlers ([exn:fail? (lambda (e) (message "Could not delete ~a: ~a" name (exn-message e)) #f)])
               (if (directory-exists? p) (delete-directory/files p) (delete-file p))
               #t))))
  (when gone?
    ;; Documents that were showing it close if they have nothing unsaved; one with unsaved
    ;; changes stays open, so nothing typed is lost.
    (define key (path-key p))
    (for ([b (in-list (all-buffers))] #:when (send b get-path))
      (define bp (path-key (send b get-path)))
      (when (and (or (equal? bp key) (string-prefix? bp (string-append key "/")))
                 (not (send b is-modified?)))
        (kill-buffer! b)))
    (set-library-target! #f)
    (message "Moved ~a to the Trash." name)
    (library-changed!)))

;; The right-click menu's rows: the registry's `library` group. The items carry the mode
;; 'library, which is no Language's name, so they never leak into a document's own menu
;; (context-items-for only returns items whose mode is in the document's Language chain).
(define library-commands
  '(new-note-here new-library-folder rename-library-item trash-library-item
    reveal-library-item copy-library-path))
(for ([c (in-list library-commands)]) (add-context-item! c #:group 'library #:mode 'library))

(define (library-context-groups)
  (define names (for/list ([it (in-list (context-items))] #:when (eq? (context-item-group it) 'library))
                  (context-item-command it)))
  ;; New / Rename, Trash / Reveal, Copy Path: separators like Finder's menu.
  (filter pair? (list (filter (lambda (n) (memq n '(new-note-here new-library-folder))) names)
                      (filter (lambda (n) (memq n '(rename-library-item trash-library-item))) names)
                      (filter (lambda (n) (not (memq n '(new-note-here new-library-folder rename-library-item trash-library-item)))) names))))

;; ---- Show Library -------------------------------------------------------------------------

(define-command (toggle-library)
  #:icon "book"
  #:aliases ("show library" "hide library" "show sidebar" "hide sidebar" "show folders" "library")
  #:help "Show or hide the Library beside your documents."
  #:title "Show Library" #:menu "View" #:menu-order 21 #:keys/mac ("Mod-Alt-s")
  #:checked sidebar-shown?
  #:when sidebar-registered?   ; the Library's view registers it (ui/sidebar.rkt)
  (define on? (not (sidebar-shown?)))
  (setting-set! 'show-library on?)
  (set-sidebar-shown! on?)
  ;; Showing it puts the keyboard in it (the filter row), so the Library is reachable without
  ;; a mouse; hiding it gives the keyboard back to the document.
  (if on? (focus-sidebar!) (run-hook 'focus-editor)))

