#lang racket/base
;; The Library sidebar on Rally (#273 lib-sidebar, #782; the old UI design §2.1 (git history)): Recent, Folders,
;; extension sections, Outline and Linked From in one column; Show Library with its state persisted;
;; a click opening a note in one tab; the selection following the current document; "•" on unsaved
;; documents; refresh on activation and after saves; the right-click actions; the empty state. The
;; sidebar is built from the Library's own modules here (tests/library-sidebar-harness.rkt), never
;; shown; through the app's window it is tests/lib-rally-test.rkt's. How the lists draw, scroll and
;; take keys is Rally's list-view and its tests.
(require "headless-host.rkt")   ; first: the sidebar is Rally elements; no racket/gui
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/runtime-path racket/class racket/file racket/list racket/path racket/string
         "library-sidebar-harness.rkt"
         "../rackmac/ext/base/commands.rkt"   ; Save All, first as the app loads it
         "../rackmac/ext/library/folders.rkt" "../rackmac/ext/library/new-note.rkt"
         "../rackmac/ext/library/recents.rkt" "../rackmac/ext/library/sidebar.rkt"
         "../rackmac/settings.rkt" "../rackmac/editor.rkt"
         (only-in "../rackmac/sidebar-slot.rkt" sidebar-shown?)
         (only-in "../rackmac/buffer-api.rkt" insert-text)
         (only-in "../rackmac/host.rkt" clipboard-text)
         "../rackmac/command.rkt" "../rackmac/hook.rkt"
         (only-in "../rackmac/ui/palette.rkt" ask-in-palette))

(define dir (make-temporary-file "rackmac-sidebar~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(setting-set! 'library-folders '())
(setting-set! 'show-library #t)
(setting-set! 'library-collapsed-sections '())
(define lib (build-path dir "Notes"))
(make-directory* (build-path lib "Clients" "Acme"))
(make-directory* (build-path lib "node_modules"))
(for ([f '("Agenda.md" "b.txt" "c.py" "d.pdf" ".hidden.md" "data.csv")])
  (display-to-file (format "# ~a\n" f) (build-path lib f)))
(display-to-file "# Engagement\n" (build-path lib "Clients" "Engagement.md"))
(display-to-file "x" (build-path lib "node_modules" "skip.md"))
;; a OneDrive-synced folder, where the sync client puts it
(define synced (build-path dir "Library" "CloudStorage" "OneDrive-Acme" "Shared Notes"))
(make-directory* synced)
(display-to-file "# Memo\n" (build-path synced "Memo.md"))
(add-library-folder-path! lib)
(enable-recent-tracking!)
(clear-recent-files!)
(void (test-sidebar))
;; Every built-in as a plain module, here, after the sidebar (rule 6: Library's modules are required above, so the
;; built-ins are too, never through the loader, which would make a second Library). Tags is a hosted section.
(define-runtime-path builtins "builtins.rkt")
(dynamic-require builtins #f)

(define (labels name) (list-labels name))
(define (is label) (lambda (l) (equal? l label)))
(define (close-all!) (for ([b (all-buffers)] #:unless (messages-buffer? b)) (kill-buffer! b)))

;; ---- the tree, as data ----------------------------------------------------------------------

(test-case "a folder shows subfolders, then notes/text/code files, sorted; other files and hidden ones do not"
  (define-values (ds fs) (folder-children lib #:all? #f))
  (check-equal? (map (lambda (p) (path->string (file-name-from-path p))) ds) '("Clients"))
  (check-equal? (map (lambda (p) (path->string (file-name-from-path p))) fs)
                '("Agenda.md" "b.txt" "c.py" "data.csv"))
  (define-values (ds2 fs2) (folder-children lib #:all? #t))
  (check-not-false (member "d.pdf" (map (lambda (p) (path->string (file-name-from-path p))) fs2))
                   "the show-all setting shows every file")
  (check-false (member ".hidden.md" (map (lambda (p) (path->string (file-name-from-path p))) fs2))))

;; ---- the column ---------------------------------------------------------------------------

(test-case "the sections, top to bottom, shown by default"
  (check-true (sidebar-shown?))
  (check-equal? (shown-list-names) '("Recent" "Folders" "Tags" "Outline" "Linked From")))

(test-case "Show Library toggles it, and the hidden state persists"
  (run-command 'toggle-library)
  (check-false (sidebar-shown?))
  (check-equal? (stored-setting-value 'show-library 'none) #f "written to settings.rkt")
  (check-false (command-checked? (find-command 'toggle-library)))
  (run-command 'toggle-library)
  (check-true (sidebar-shown?))
  (check-equal? (stored-setting-value 'show-library 'none) #t)
  (check-true (command-checked? (find-command 'toggle-library))))

(test-case "View > Show Library is a checkable item; ⌥⌘S on macOS; Save All keeps its menu item without a key"
  (check-equal? (command-menu (find-command 'toggle-library)) "View")
  (check-true (command-checked? (find-command 'toggle-library)))
  (check-equal? (default-key-strings 'toggle-library 'mac) '("Mod-Alt-s"))
  (check-equal? (default-key-strings 'save-all 'mac) '())
  (check-equal? (command-menu (find-command 'save-all)) "File"))

(test-case "a section's header collapses it, saved under its name"
  (press-named! "Recent section")
  (check-not-false (memq 'recent (setting-ref 'library-collapsed-sections)))
  (check-false (member "Recent" (shown-list-names)))
  (press-named! "Recent section")
  (check-not-false (member "Recent" (shown-list-names))))

;; ---- Folders --------------------------------------------------------------------------------

(test-case "Folders: one open row per Library folder, its folders and files inside"
  (refresh-sidebar!)
  (define ls (labels 'folders))
  (check-equal? (take ls 6) '("Notes" "Clients" "Agenda.md" "b.txt" "c.py" "data.csv"))
  (check-false (member "d.pdf" ls))
  (check-false (member "node_modules" ls))
  (check-false (member "Engagement.md" ls) "a subfolder stays closed until opened"))

(test-case "a click on a folder opens it in the tree"
  (activate-row! 'folders (is "Clients"))
  (check-not-false (member "Engagement.md" (labels 'folders))))

(test-case "a synced (OneDrive) folder appears like any folder"
  (add-library-folder-path! synced)
  (check-not-false (member "Shared Notes" (labels 'folders)))
  (check-not-false (member "Memo.md" (labels 'folders)))
  (remove-library-folder-path! synced)
  (check-false (member "Shared Notes" (labels 'folders))))

(test-case "a click opens a file in a single tab, however often"
  (close-all!)
  (activate-row! 'folders (is "Agenda.md"))
  (activate-row! 'folders (is "Agenda.md"))
  (check-equal? (length (filter (lambda (b) (equal? (send b get-name) "Agenda.md")) (all-buffers))) 1)
  (check-equal? (send (current-buffer) get-name) "Agenda.md"))

(test-case "Recent lists opened files; the selection follows the current document"
  (check-not-false (member "Agenda.md" (labels 'recent)))
  (check-equal? (selected-label 'recent) "Agenda.md")
  (check-equal? (selected-label 'folders) "Agenda.md"))

(test-case "an open document with unsaved changes gets \"•\" in both sections"
  (define b (current-buffer))
  (insert-text "more\n" b)
  (check-not-false (member "• Agenda.md" (labels 'folders)))
  (check-not-false (member "• Agenda.md" (labels 'recent)))
  (run-command 'save)
  (check-not-false (member "Agenda.md" (labels 'folders)))
  (check-false (member "• Agenda.md" (labels 'folders))))

(test-case "refresh: after our own saves, and when the window is activated"
  (display-to-file "x" (build-path lib "Added outside.md"))
  (check-false (member "Added outside.md" (labels 'folders)))
  (run-hook 'window-activated)
  (check-not-false (member "Added outside.md" (labels 'folders)))
  (display-to-file "x" (build-path lib "Another.md"))
  (insert-text "x" (current-buffer))
  (run-command 'save)
  (check-not-false (member "Another.md" (labels 'folders)) "rescanned after a save"))

;; ---- right-click actions ------------------------------------------------------------------

(test-case "the right-click menu is the registry's `library` group"
  (define names (apply append (library-context-groups)))
  (check-equal? (sort names symbol<?)
                (sort '(new-note-here new-library-folder rename-library-item trash-library-item
                        reveal-library-item copy-library-path
                        open-as-document) symbol<?)))      ; projection-commands.rkt, loaded by commands.rkt

(test-case "New Note Here makes the note in the chosen folder"
  (select-row! 'folders (is "Clients"))
  (run-command 'new-note-here)
  (check-true (file-exists? (build-path lib "Clients" "Untitled 1.md")))
  (check-equal? (send (current-buffer) get-name) "Untitled 1.md"))

(test-case "New Folder… and Rename… take the name as their argument"
  (select-row! 'folders (is "Notes"))
  (run-command 'new-library-folder "Matters")
  (check-true (directory-exists? (build-path lib "Matters")))
  (check-not-false (member "Matters" (labels 'folders)))
  ;; rename a file that is open: the document follows it
  (define old (build-path lib "b.txt"))
  (define b (open-file! old))
  (select-row! 'folders (is "b.txt"))
  (run-command 'rename-library-item "Brief.txt")
  (check-true (file-exists? (build-path lib "Brief.txt")))
  (check-false (file-exists? old))
  (check-equal? (send b get-name) "Brief.txt")
  (check-not-false (member "Brief.txt" (labels 'folders)))
  ;; a Library folder itself is not renamed or trashed from here
  (select-row! 'folders (is "Notes"))
  (check-false (command-enabled? (find-command 'rename-library-item)))
  (check-false (command-enabled? (find-command 'trash-library-item))))

(test-case "New Folder… acts on the row chosen when it started, though a refresh while it asks moves the target"
  ;; The window coming back to the front (the palette closing) refreshes the sidebar. The target is captured
  ;; when the command starts (add-start-capturer!), so the name it asks for goes to the chosen folder.
  (define open-doc (open-file! (build-path lib "Agenda.md")))
  (set-current-buffer! open-doc)
  (refresh-sidebar!)
  (select-row! 'folders (is "Clients"))
  (check-equal? (library-target) (list 'folder (path->string (build-path lib "Clients"))) "choosing a row makes it the target")
  (define initial #f)
  (set-argument-asker! (lambda (c specs)
                         (refresh-sidebar!)                    ; what the palette's closing does
                         (set-library-target! (list 'file (path->string (build-path lib "Agenda.md"))))
                         (set! initial (arg-spec-option (car specs) 'initial))
                         (list "Briefs")))
  (run-command 'new-library-folder)
  (set-argument-asker! ask-in-palette)
  (check-true (directory-exists? (build-path lib "Clients" "Briefs")) "made in the folder chosen at the start")
  (check-equal? initial "New Folder" "the suggested name was read from the chosen folder")
  (kill-buffer! open-doc))

(test-case "Move to Trash: the system's trash; if that fails, it asks before deleting"
  (define p (build-path lib "c.py"))
  (define asked #f)
  (define runner-got #f)
  (select-row! 'folders (is "c.py"))
  (parameterize ([move-to-trash-runner (lambda (q) (set! runner-got q) #t)]
                 [confirm-delete-permanently? (lambda (n) (set! asked n) #t)])
    (run-command 'trash-library-item))
  (check-equal? runner-got p)
  (check-false asked "the trash took it: no question")
  (check-true (file-exists? p) "(the fake trash did not really move it)")
  (select-row! 'folders (is "c.py"))
  (parameterize ([move-to-trash-runner (lambda (q) #f)]
                 [confirm-delete-permanently? (lambda (n) (set! asked n) #f)])
    (run-command 'trash-library-item))
  (check-equal? asked "c.py")
  (check-true (file-exists? p) "declined: nothing deleted")
  (select-row! 'folders (is "c.py"))
  (parameterize ([move-to-trash-runner (lambda (q) #f)]
                 [confirm-delete-permanently? (lambda (n) #t)])
    (run-command 'trash-library-item))
  (check-false (file-exists? p))
  (check-false (member "c.py" (labels 'folders))))

(test-case "the Finder script gets the path as an argument, never inside its text"
  (define argv (trash-argv (build-path lib "it's \"odd\".md")))
  (check-equal? (car argv) "osascript")
  (check-equal? (last argv) (path->string (build-path lib "it's \"odd\".md")))
  (check-false (ormap (lambda (a) (string-contains? a "odd")) (drop-right argv 1))))

(test-case "Copy Path"
  (select-row! 'folders (is "Agenda.md"))
  (run-command 'copy-library-path)
  (check-equal? (clipboard-text) (path->string (build-path lib "Agenda.md"))))

;; ---- empty state --------------------------------------------------------------------------

(test-case "with no Library folders: the explanation and an Add Folder… row that adds one"
  (define saved (library-folder-paths))
  (setting-set! 'library-folders '())
  (check-equal? (labels 'folders) (list empty-library-text "Add Folder…"))
  (parameterize ([pick-folder-directory (lambda () lib)])
    (activate-row! 'folders (is "Add Folder…")))
  (check-equal? (library-folder-paths) (list (path->string lib)))
  (check-equal? (car (labels 'folders)) "Notes")
  (setting-set! 'library-folders saved))

(test-case "Recent shows the last ten"
  (define more (build-path dir "More"))
  (make-directory* more)
  (for ([k (in-range 12)])
    (define p (build-path more (format "Recent ~a.md" k)))
    (display-to-file "x" p #:exists 'replace)
    (open-file! p))
  (check-equal? (length (labels 'recent)) 10 "the sidebar's cap")
  (close-all!)
  (clear-recent-files!)
  (refresh-sidebar!))
