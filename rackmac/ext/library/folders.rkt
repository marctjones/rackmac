#lang racket/base
;; The Library (#272 lib-folders): an ordered list of folders the person chose, persisted as
;; the `library-folders` setting (rackmac/settings.rkt). A folder is a folder: a plain one, or
;; one a sync client keeps up to date (OneDrive, SharePoint under OneDrive, iCloud Drive) --
;; Rackmac reads and writes files, the sync client does the syncing (the old UI design §2.1 (git history)).
;;
;; Paths are stored as strings, not `path?` values: put-preferences writes under
;; `with-pref-params`, which turns off `print-struct`, and a `path?` (like a struct) prints
;; unreadable that way (rackmac/library/recents.rkt hit the same thing first).
;;
;; Pure data plus the Add/Remove Folder commands; the sidebar is rackmac/library/sidebar.rkt (#273).
;; Quick Open's project search (quick-open-fallback!, below) comes from the core's quick-open.rkt,
;; not commands.rkt, so the Library needs nothing of commands.rkt (fast path §4). Its `quick-open`
;; redefines commands.rkt's, so this module must load after commands.rkt: app.rkt requires
;; commands.rkt first, and once the Library is an extension the loader runs after the core.
(require racket/list racket/string racket/path racket/file
         racket/class (only-in "../../host.rkt" choose-file/modal)
         "../../settings.rkt" "../../command.rkt" "../../editor.rkt" "../../picker.rkt" "../../fuzzy.rkt"
         "../../quick-open.rkt")
(provide library-folder-paths add-library-folder-path! remove-library-folder-path!
         selected-library-folder library-target-folder candidate-library-folders
         skip-library-dirs
         library-folder-status library-folder-hint
         pick-folder-directory
         library-files library-file-title rank-library-files)

(define-setting library-folders
  #:contract (lambda (v) (and (list? v) (andmap string? v)))
  #:default '()
  #:doc "The folders that make up your Library, in order."
  #:category "Library")

(define (library-folder-paths) (setting-ref 'library-folders))
(define (set-library-folder-paths! ps) (setting-set! 'library-folders ps))

(define (normalize-dir p) (path->string (simplify-path (path->complete-path p))))

(define (add-library-folder-path! p)
  (define n (normalize-dir p))
  (unless (member n (library-folder-paths))
    (set-library-folder-paths! (append (library-folder-paths) (list n)))))

(define (remove-library-folder-path! p)
  (define n (normalize-dir p))
  (set-library-folder-paths! (remove n (library-folder-paths))))

;; The folder New Note (and Quick Open) use: the sidebar's New Note Here (#273) names one by
;; parameterizing `library-target-folder`; otherwise the first Library folder, existing or not
;; (a missing first folder is still reported, never silently skipped).
(define library-target-folder (make-parameter #f))
(define (selected-library-folder)
  (define fs (library-folder-paths))
  (or (library-target-folder) (and (pair? fs) (car fs))))

;; ---- Add Folder… suggestions ------------------------------------------------------------
;; `home` is a parameter so a test can point this at a fake tree instead of the real
;; ~/Library/CloudStorage. Only folders that exist and are not already in the Library are
;; offered (the old UI design §2.1 (git history): Documents, OneDrive-*, OneDrive-SharedLibraries-* under
;; CloudStorage, and iCloud Drive).
(define (onedrive-candidates cloud-storage)
  (if (directory-exists? cloud-storage)
      (sort (for/list ([d (in-list (directory-list cloud-storage))]
                       #:when (regexp-match? #rx"^OneDrive-" (path->string d)))
              (build-path cloud-storage d))
            string<? #:key path->string)
      '()))

(define (candidate-library-folders [home (find-system-path 'home-dir)])
  (define cloud-storage (build-path home "Library" "CloudStorage"))
  (define icloud (build-path home "Library" "Mobile Documents" "com~apple~CloudDocs"))
  (define documents (build-path home "Documents"))
  (define already (map normalize-dir (filter directory-exists? (library-folder-paths))))
  (filter (lambda (p) (and (directory-exists? p) (not (member (normalize-dir p) already))))
          (list* documents icloud (onedrive-candidates cloud-storage))))

;; The dialog itself: a parameter (docs/DEVELOPMENT.md: "dialogs that ask the user something
;; are parameters") so tests can answer without a native folder picker. The default starts
;; the OS dialog at the first suggestion that exists, if any.
(define pick-folder-directory
  (make-parameter
   (lambda ()
     (define cands (candidate-library-folders))
     (define chosen (choose-file/modal 'folder #:title "Add Folder"
                                       #:directory (and (pair? cands) (path->string (car cands)))))
     (and chosen (pair? chosen) (car chosen)))))

(define-command (add-library-folder)
  #:icon "book"
  #:aliases ("add folder" "add library folder" "new library folder" "add notes folder")
  #:help "Add a folder to your Library."
  #:title "Add Folder…" #:menu "File" #:menu-order 15
  #:doc "Choose a folder -- a plain folder, or one a OneDrive/SharePoint/iCloud Drive sync client already keeps up to date -- and add it to your Library."
  (define p ((pick-folder-directory)))
  (when p
    (add-library-folder-path! (path->string p))
    (message "Added ~a to your Library." (path->string p))))

;; ---- Remove Folder ------------------------------------------------------------------------
;; No sidebar yet to click a folder in (#273), so Remove Folder picks from the list; a folder
;; that no longer exists (unmounted drive, renamed share) is never fatal -- it shows a hint
;; here instead of being silently dropped or crashing anything that reads the Library.
(define (library-folder-status p) (if (directory-exists? p) 'ok 'missing))
(define (library-folder-hint p)
  (case (library-folder-status p) [(missing) "not found -- check that it is connected"] [else ""]))

;; Remove Folder asks for the folder as an argument: each row is the folder's path, with its status
;; ("not found -- check that it is connected") beside it, as the list always showed.
(define (library-folder-rows)
  (for/list ([p (library-folder-paths)]) (list p (library-folder-hint p) p)))

(define-command (remove-library-folder
                 [choice (ask-choice "Folder" library-folder-rows #:describe "a Library folder")])
  #:when (lambda () (pair? (library-folder-paths)))
  #:icon "book"
  #:aliases ("remove folder" "remove library folder" "delete library folder")
  #:help "Remove a folder from your Library (its files are not touched)."
  #:title "Remove Folder…" #:menu "File" #:menu-order 16
  #:doc "Choose one of your Library folders to remove. The folder and its files are left alone on disk."
  (remove-library-folder-path! choice)
  (message "Removed ~a from your Library." choice))

;; ---- lib-quick-open (#290): every note the Library holds, and its title -------------------
;; The same file kinds the Folders tree will show (the old UI design §2.1 (git history)); the same directory
;; skip-list rackmac/commands.rkt's project-root Quick Open already uses.
(define library-file-extensions '(#".md" #".markdown" #".txt" #".rkt" #".py"))
(define skip-library-dirs '(".git" "node_modules" "compiled" ".svn" ".hg" "__pycache__"))

(define (library-files)
  (append*
   (for/list ([f (in-list (library-folder-paths))] #:when (directory-exists? f))
     (for/list ([p (in-directory f (lambda (d) (not (member (path->string (file-name-from-path d)) skip-library-dirs))))]
                #:when (and (file-exists? p) (member (path-get-extension p) library-file-extensions)))
       p))))

;; A note's title is its first heading -- among the first 40 lines, so a blank line or a bit
;; of YAML front matter before it does not defeat the search -- else its bare file name; the
;; same convention New Note's rename-on-first-save uses (rackmac/library/new-note.rkt's
;; first-heading-title, which works on a buffer rather than a file on disk).
(define (library-file-title p)
  (define name (path->string (file-name-from-path p)))
  (define (first-heading)
    (for/or ([line (in-list (with-handlers ([exn:fail? (lambda (e) '())])
                              (call-with-input-file p (lambda (in) (for/list ([l (in-lines in)] [_ (in-range 40)]) l)))))])
      (define m (regexp-match #px"^#{1,6}[ \t]+(.+?)[ \t]*$" line))
      (and m (let ([t (string-trim (cadr m))]) (and (not (string=? t "")) t)))))
  (cond
    [(member (path-get-extension p) '(#".md" #".markdown"))
     (or (first-heading) name)]
    [else name]))

;; A title match always ranks above a path-only match -- no single per-field fuzzy score can
;; express that (fuzzy.rkt's field-score picks whichever field scores best, title or path), so
;; this filters in two passes instead: everything whose *title* matches, best first, then
;; everything else whose *path* matches, best first, with no repeats between the two.
(define (rank-library-files query files)
  (define titled (for/list ([p (in-list files)]) (cons (library-file-title p) p)))
  (define title-hits (fuzzy-filter* query titled (lambda (tp) (list (car tp)))))
  (define hit-paths (map cdr title-hits))
  (define rest (filter (lambda (tp) (not (member (cdr tp) hit-paths))) titled))
  (define path-hits (fuzzy-filter* query rest (lambda (tp) (list (path->string (cdr tp))))))
  (map cdr (append title-hits path-hits)))

;; The Library's files by title, with the path as the detail; before any Library folder, the project's files
;; (quick-open.rkt). Read each time Quick Open asks.
(define (quick-open-rows)
  (if (pair? (library-folder-paths))
      (for/list ([p (in-list (library-files))]) (list (library-file-title p) (path->string p) (path->string p)))
      (project-file-rows)))
;; In a Library, ranked by title, then by path (rank-library-files); else the picker's fuzzy match.
(define (quick-open-rank q its)
  (cond
    [(pair? (library-folder-paths))
     (define by-path (for/hash ([it (in-list its)]) (values (caddr it) it)))
     (filter values (for/list ([p (in-list (rank-library-files q (map (lambda (it) (string->path (caddr it))) its)))])
                      (hash-ref by-path (path->string p) #f)))]
    [else (default-rank q its)]))

;; Redefines `quick-open` (still the same command symbol and shortcut; docs/DEVELOPMENT.md:
;; never rename a command's symbol) to search the Library when it has folders, falling back to
;; the core's project-root search (quick-open.rkt) otherwise.
(define-command (quick-open [path (ask-choice "Open" quick-open-rows #:rank quick-open-rank #:detail-heading "Path"
                                            #:describe "a note or file")])
  #:icon "search"
  #:aliases ("find file in project" "fuzzy open" "go to file" "find note" "open note")
  #:help "Type part of a title or file name to open it."
  #:title "Quick Open…" #:menu "File" #:menu-order 12 #:keys ("Mod-Shift-o")
  #:doc "Searches your Library by title, then by path; without a Library, falls back to fuzzy-finding a file under the project root."
  (quick-open-fallback! path))
