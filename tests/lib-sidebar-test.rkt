#lang racket/base
;; The Library sidebar (#273 lib-sidebar; docs/UI-DESIGN.md S2.1, #331 option (a)): Recent and
;; Folders on the bench beside the tabs, the painted filter row, View > Show Library (⌥⌘S) with
;; its state persisted, keyboard reachability, right-click actions, the empty state, refresh
;; on activate and after saves, and bench colors checked headless in both appearances.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/runtime-path racket/class racket/gui/base racket/file racket/list racket/path racket/string
         "ui-harness.rkt"
         "../rackmac/ext/base/commands.rkt"   ; Show Toolbar, Save All (library/folders.rkt no longer brings commands.rkt in), first as app.rkt does
         "../rackmac/ext/library/folders.rkt" "../rackmac/ext/library/new-note.rkt"
         "../rackmac/ext/library/start-screen.rkt" "../rackmac/ext/library/recents.rkt"
         "../rackmac/ext/library/sidebar.rkt"
         "../rackmac/ext/library/ui/sidebar.rkt" "../rackmac/ui/bench-list.rkt" "../rackmac/ui/tokens.rkt" "../rackmac/ui/context-menu.rkt"
         "../rackmac/settings.rkt" "../rackmac/store.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text)
         (only-in "../rackmac/command.rkt" call-with-answers set-argument-asker! arg-spec-option)
         (only-in "../rackmac/ui/palette.rkt" ask-in-palette)
         "../rackmac/command.rkt" "../rackmac/keymap.rkt" "../rackmac/hook.rkt" "../rackmac/eval.rkt"
         (only-in "../rackmac/ext/library/ui/start-screen.rkt" sv-item-kind))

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
;; the built-in extensions, as the app loads them: Tags is one, a hosted sidebar section (G2/G3)
;; Every built-in as a plain module, here, after the window (rule 6: Library's modules are required above, so the
;; built-ins are too, never through the loader, which would make a second Library).
(define-runtime-path builtins "builtins.rkt")
(dynamic-require builtins #f)

;; Polls `ready?` while the event queue runs, up to `limit` seconds; returns whether it held.
(define (wait-until ready? [limit 5])
  (define deadline (+ (current-inexact-milliseconds) (* 1000 limit)))
  (let loop ()
    (cond [(ready?) #t]
          [(> (current-inexact-milliseconds) deadline) #f]
          [else (yield (alarm-evt (+ (current-inexact-milliseconds) 10))) (loop)])))

(define f (make-main-frame))     ; hidden: show is never called
(define (panel) (main-sidebar))
(define (folders) (send (panel) get-folders-list))
(define (recent) (send (panel) get-recent-list))
(define (outline) (send (panel) get-outline-list))
(define (labels lst) (map bench-row-label (send lst all-rows)))
(define (row-for lst label)
  (findf (lambda (i) (equal? (bench-row-label i) label)) (send lst all-rows)))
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

;; ---- in the window ------------------------------------------------------------------------

(test-case "the sidebar sits left of the document area, shown by default"
  (check-true (sidebar-shown?))
  (check-eq? (car (send (main-body) get-children)) (panel))
  (check-true (is-a? (folders) bench-list%) "Folders is a painted list on the bench (#331 a)")
  (check-true (is-a? (recent) bench-list%) "and so is Recent (painted, not mrlib/hierlist: its selection and arrows are the OS's blue)"))

(test-case "Show Library toggles it, and the hidden state persists"
  (run-command 'toggle-library)
  (check-false (sidebar-shown?))
  (check-false (memq (panel) (send (main-body) get-children)))
  (check-equal? (stored-setting-value 'show-library 'none) #f "written to settings.rkt")
  (check-false (command-checked? (find-command 'toggle-library)))
  (run-command 'toggle-library)
  (check-true (sidebar-shown?))
  (check-equal? (stored-setting-value 'show-library 'none) #t)
  (check-true (command-checked? (find-command 'toggle-library))))

(test-case "View > Show Library, a checkable item beside Show Toolbar"
  (define view (menu-for-title "View"))
  (send view on-demand)
  (define labels (for/list ([i (send view get-items)] #:when (is-a? i labelled-menu-item<%>))
                   (regexp-replace #px"(\t.*|  .*)$" (send i get-label) "")))
  (check-not-false (member "Show Library" labels))
  (check-equal? (cadr (member "Show Toolbar" labels)) "Show Library")
  (check-true (is-a? (menu-item-for 'toggle-library) checkable-menu-item%))
  (check-true (send (menu-item-for 'toggle-library) is-checked?)))

(test-case "a click opens after the list has finished with the click (queued), not inside it"
  (close-all!)
  (define fl (folders))
  (define row (row-for fl "Agenda.md"))
  (send fl select-quietly! #f)
  (send fl click-row! row)
  (check-true (no-document-open?) "nothing yet: still inside the click")
  ;; bounded wait, not one drain: under load the queued open may not have run yet (#530)
  (wait-until (lambda () (not (no-document-open?))))
  (check-equal? (send (current-buffer) get-name) "Agenda.md"))

(test-case "⌥⌘S is Show Library on macOS; Save All keeps its menu item without a key"
  (check-equal? (default-key-strings 'toggle-library 'mac) '("Mod-Alt-s"))
  (check-equal? (default-key-strings 'save-all 'mac) '())
  (check-equal? (command-menu (find-command 'save-all)) "File"))

(test-case "Folders: one open row per Library folder, its folders and files inside"
  (send (panel) refresh-all!)
  (define ls (labels (folders)))
  (check-equal? (take ls 6) '("Notes" "Clients" "Agenda.md" "b.txt" "c.py" "data.csv"))
  (check-false (member "d.pdf" ls))
  (check-false (member "node_modules" ls))
  (check-false (member "Engagement.md" ls) "a subfolder stays closed until opened"))

(test-case "a synced (OneDrive) folder appears like any folder"
  (add-library-folder-path! synced)
  (check-not-false (member "Shared Notes" (labels (folders))))
  (check-not-false (member "Memo.md" (labels (folders))))
  (remove-library-folder-path! synced)
  (check-false (member "Shared Notes" (labels (folders)))))

(test-case "keyboard: arrows move without opening, Right/Left open and close a folder, Return opens a file"
  (close-all!)
  (define fl (folders))
  (send fl select-quietly! (row-for fl "Clients"))
  (send fl on-char (new key-event% [key-code 'right]))      ; select-in: opens, selects its first row
  (check-not-false (member "Engagement.md" (labels fl)))
  (check-equal? (bench-row-label (send fl get-selected)) "Acme")
  (send fl on-char (new key-event% [key-code 'down]))
  (check-equal? (bench-row-label (send fl get-selected)) "Engagement.md")
  (check-true (no-document-open?) "moving the selection opens nothing")
  (send (panel) on-subwindow-char fl (new key-event% [key-code #\return]))
  (check-equal? (send (current-buffer) get-name) "Engagement.md")
  (send fl on-char (new key-event% [key-code 'left]))       ; select-out: back to the folder row
  (check-equal? (bench-row-label (send fl get-selected)) "Clients")
  (send (panel) on-subwindow-char fl (new key-event% [key-code #\return]))   ; Return on a folder closes it
  (check-false (member "Engagement.md" (labels fl))))

(test-case "Tab goes filter row -> Recent -> Folders -> Tags -> Outline -> Linked From -> document; Shift+Tab goes back"
  (define p (panel))
  (define fr (send p get-filter-row))
  (define tags (send p get-tags-list))
  (define linked (send p get-linked-list))
  (check-eq? (send p next-focus fr #f) (recent))
  (check-eq? (send p next-focus (recent) #f) (folders))
  (check-eq? (send p next-focus (folders) #f) tags)
  (check-eq? (send p next-focus tags #f) (outline))
  (check-eq? (send p next-focus (outline) #f) linked)
  (check-eq? (send p next-focus linked #f) 'document)
  (check-eq? (send p next-focus linked #t) (outline))
  (check-eq? (send p next-focus (outline) #t) tags)
  (check-eq? (send p next-focus tags #t) (folders))
  (check-eq? (send p next-focus (folders) #t) (recent))
  (check-eq? (send p next-focus fr #t) 'document)
  (check-true (send p on-subwindow-char fr (new key-event% [key-code #\tab])) "the panel handles Tab itself")
  ;; a collapsed section drops out of the order, and its header persists that
  (send p toggle-section! 'recent)
  (check-eq? (send p next-focus fr #f) (folders))
  (check-equal? (setting-ref 'library-collapsed-sections) '(recent))
  (send p toggle-section! 'recent)
  (check-eq? (send p next-focus fr #f) (recent))
  (send p toggle-section! 'outline)
  (check-eq? (send p next-focus tags #f) linked)
  (check-equal? (setting-ref 'library-collapsed-sections) '(outline))
  (send p toggle-section! 'outline)
  (send p toggle-section! 'linked-from)
  (send p toggle-section! 'tags)
  (check-eq? (send p next-focus (folders) #f) (outline))
  (check-eq? (send p next-focus (outline) #f) 'document)
  (send p toggle-section! 'linked-from)
  (send p toggle-section! 'tags))

(test-case "the filter row is a painted row that opens Quick Open on Return, Space or a click"
  (check-true (is-a? (send (panel) get-filter-row) filter-row%))
  (check-false (is-a? (send (panel) get-filter-row) text-field%) "no native field on the bench")
  (define ran 0)
  (define fr (new filter-row% [parent (new frame% [label "t"])] [on-activate (lambda () (set! ran (add1 ran)))]))
  (send fr on-char (new key-event% [key-code #\return]))
  (send fr on-char (new key-event% [key-code #\space]))
  (send fr on-event (new mouse-event% [event-type 'left-up]))
  (check-equal? ran 3))

(test-case "click (Return) opens a file in a single tab, however often"
  (close-all!)
  (define fl (folders))
  (send fl select-quietly! (row-for fl "Agenda.md"))
  (send fl activate-selected!)
  (send fl activate-selected!)
  (check-equal? (length (filter (lambda (b) (equal? (send b get-name) "Agenda.md")) (all-buffers))) 1)
  (check-equal? (send (current-buffer) get-name) "Agenda.md"))

(test-case "Recent lists opened files; the selection follows the current document"
  (send (panel) refresh-recent!)
  (check-not-false (member "Agenda.md" (labels (recent))))
  (check-equal? (bench-row-label (send (recent) get-selected)) "Agenda.md")
  (check-equal? (bench-row-label (send (folders) get-selected)) "Agenda.md"))

(test-case "an open document with unsaved changes gets \"•\" in both sections"
  (define b (current-buffer))
  (insert-text "more\n" b)
  (check-not-false (member "• Agenda.md" (labels (folders))))
  (check-not-false (member "• Agenda.md" (labels (recent))))
  (run-command 'save)
  (check-not-false (member "Agenda.md" (labels (folders))))
  (check-false (member "• Agenda.md" (labels (folders)))))

(test-case "refresh: after our own saves, and when the window is activated"
  (display-to-file "x" (build-path lib "Added outside.md"))
  (check-false (member "Added outside.md" (labels (folders))))
  (run-hook 'window-activated)
  (check-not-false (member "Added outside.md" (labels (folders))))
  (display-to-file "x" (build-path lib "Another.md"))
  (insert-text "x" (current-buffer))
  (run-command 'save)
  (check-not-false (member "Another.md" (labels (folders))) "rescanned after a save"))

;; ---- right-click actions ------------------------------------------------------------------

(test-case "the right-click menu is the registry's `library` group, and stays out of documents' menus"
  (define names (apply append (library-context-groups)))
  (check-equal? (sort names symbol<?)
                (sort '(new-note-here new-library-folder rename-library-item trash-library-item
                        reveal-library-item copy-library-path
                        open-as-document) symbol<?))      ; projection-commands.rkt, loaded by commands.rkt
  (for ([m '(markdown-mode text-mode racket-mode)])
    (check-false (ormap (lambda (n) (memq n names)) (apply append (editor-menu-groups m)))
                 (format "not in the ~a document menu" m)))
  (define menu (build-popup-menu (library-context-groups)))
  (check-equal? (length (filter (lambda (i) (is-a? i separator-menu-item%)) (send menu get-items))) 2))

(test-case "New Note Here makes the note in the chosen folder"
  (set-library-target! (list 'folder (path->string (build-path lib "Clients"))))
  (run-command 'new-note-here)
  (check-true (file-exists? (build-path lib "Clients" "Untitled 1.md")))
  (check-equal? (send (current-buffer) get-name) "Untitled 1.md"))

(test-case "New Folder… and Rename…"
  (set-library-target! (list 'root (path->string lib)))
  (call-with-answers '("Matters") (lambda () (run-command 'new-library-folder)))   ; its name is declared (A7)
  (check-true (directory-exists? (build-path lib "Matters")))
  (check-not-false (member "Matters" (labels (folders))))
  ;; rename a file that is open: the document follows it
  (define old (build-path lib "b.txt"))
  (define b (open-file! old))
  (set-library-target! (list 'file (path->string old)))
  (run-command 'rename-library-item "Brief.txt")
  (check-true (file-exists? (build-path lib "Brief.txt")))
  (check-false (file-exists? old))
  (check-equal? (send b get-name) "Brief.txt")
  (check-not-false (member "Brief.txt" (labels (folders))))
  ;; a Library folder itself is not renamed or trashed from here
  (set-library-target! (list 'root (path->string lib)))
  (check-false (command-enabled? (find-command 'rename-library-item)))
  (check-false (command-enabled? (find-command 'trash-library-item))))

(test-case "New Folder… acts on the row chosen when it started, though a refresh while it asks moves the target"
  ;; The window coming back to the front (the palette closing) runs `refresh-all!`. With a document open, that
  ;; selects the document's row again, and the row selected last is the target. The target is captured when the
  ;; command starts (add-start-capturer!), so the name it asks for goes to the chosen folder.
  (define open-doc (open-file! (build-path lib "Agenda.md")))
  (set-current-buffer! open-doc)
  (send (panel) refresh-all!)
  (define chosen (list 'folder (path->string (build-path lib "Clients"))))
  (send (folders) select-quietly! (row-for (folders) "Clients"))
  (check-equal? (library-target) chosen "choosing a row makes it the target")
  (define initial #f)
  (set-argument-asker! (lambda (c specs)
                         (send (panel) refresh-all!)           ; what the palette's closing does
                         (set! initial (arg-spec-option (car specs) (quote initial)))
                         (list "Briefs")))
  (run-command 'new-library-folder)
  (set-argument-asker! ask-in-palette)
  (check-not-equal? (library-target) chosen "the refresh did move the target")
  (check-true (directory-exists? (build-path lib "Clients" "Briefs")) "made in the folder chosen at the start")
  (check-equal? initial "New Folder" "the suggested name was read from the chosen folder")
  (kill-buffer! open-doc))

(test-case "Move to Trash uses the Finder; if that fails, it asks before deleting"
  (define p (build-path lib "c.py"))
  (define asked #f)
  (define runner-got #f)
  (set-library-target! (list 'file (path->string p)))
  (parameterize ([move-to-trash-runner (lambda (q) (set! runner-got q) #t)]
                 [confirm-delete-permanently? (lambda (n) (set! asked n) #t)])
    (run-command 'trash-library-item))
  (check-equal? runner-got p)
  (check-false asked "the Finder took it: no question")
  (check-true (file-exists? p) "(the fake Finder did not really move it)")
  (set-library-target! (list 'file (path->string p)))
  (parameterize ([move-to-trash-runner (lambda (q) #f)]
                 [confirm-delete-permanently? (lambda (n) (set! asked n) #f)])
    (run-command 'trash-library-item))
  (check-equal? asked "c.py")
  (check-true (file-exists? p) "declined: nothing deleted")
  (set-library-target! (list 'file (path->string p)))
  (parameterize ([move-to-trash-runner (lambda (q) #f)]
                 [confirm-delete-permanently? (lambda (n) #t)])
    (run-command 'trash-library-item))
  (check-false (file-exists? p))
  (check-false (member "c.py" (labels (folders)))))

(test-case "the Finder script gets the path as an argument, never inside its text"
  (define argv (trash-argv (build-path lib "it's \"odd\".md")))
  (check-equal? (car argv) "osascript")
  (check-equal? (last argv) (path->string (build-path lib "it's \"odd\".md")))
  (check-false (ormap (lambda (a) (string-contains? a "odd")) (drop-right argv 1))))

(test-case "Copy Path"
  (set-library-target! (list 'file (path->string (build-path lib "Agenda.md"))))
  (run-command 'copy-library-path)
  (check-equal? (send the-clipboard get-clipboard-string 0) (path->string (build-path lib "Agenda.md"))))

;; ---- empty state --------------------------------------------------------------------------

(test-case "with no Library folders: the explanation and an Add Folder… row that adds one"
  (define saved (library-folder-paths))
  (setting-set! 'library-folders '())
  (define rows (send (folders) all-rows))
  (check-equal? (map bench-row-label rows) (list empty-library-text "Add Folder…"))
  (check-false (send (car rows) get-allow-selection?) "the explanation is not a row you can select")
  (send (folders) select-quietly! (cadr rows))
  (parameterize ([pick-folder-directory (lambda () lib)])
    (send (panel) on-subwindow-char (folders) (new key-event% [key-code #\return])))
  (check-equal? (library-folder-paths) (list (path->string lib)))
  (check-equal? (car (labels (folders))) "Notes")
  (setting-set! 'library-folders saved))

;; ---- the bench, headless, in both appearances ---------------------------------------------

(test-case "bench tokens: text on the bench is readable, the same bench in both appearances"
  (for ([a appearances])
    (check-true (>= (contrast-ratio (token-hex 'bench-text a) (token-hex 'bench a)) 4.5) (format "~a bench-text" a))
    (check-true (>= (contrast-ratio (token-hex 'bench-heading a) (token-hex 'bench a)) 4.5) (format "~a bench-heading" a))
    (check-true (>= (contrast-ratio (token-hex 'accent a) (token-hex 'bench a)) 3.0) (format "~a accent marker" a))))

(test-case "the filter row and section headers paint the bench with readable text"
  (for* ([a appearances] [s scales] [focused? '(#f #t)])
    (with-appearance a
      (lambda ()
        (define bm (render-bitmap 240 36 (lambda (dc) (draw-filter-row dc 240 36 #:focused? focused? #:shortcut "⇧⌘O"))
                                  #:scale s))
        (write-tour-png! (format "sidebar-filter-~a-~a~a" a s (if focused? "-focused" "")) bm)
        (check-equal? (dominant-color bm) (token-hex 'bench a))
        (check-true (>= (ink-contrast bm (token-hex 'bench a)) 4.5))
        (check-equal? (bitmap-pixel-hex bm 0.5 18) (if focused? (token-hex 'accent a) (token-hex 'bench a))
                      "the 2 px accent marker only when focused")
        (define hb (render-bitmap 240 26 (lambda (dc) (draw-section-header dc 240 26 "Folders")) #:scale s))
        (check-equal? (dominant-color hb) (token-hex 'bench a))
        (check-equal? (bitmap-pixel-hex hb 100 0) (token-hex 'bench-rule a) "the rule above the section")
        (check-true (>= (ink-contrast hb (token-hex 'bench a)) 4.5))))))

(define (slot-for lst row) (findf (lambda (s) (eq? (bench-slot-row s) row)) (send lst current-slots 240)))

(test-case "the Folders list itself draws on the bench: no white boxes, readable rows, a marker on the selection"
  (for ([a appearances])
    (with-appearance a
      (lambda ()
        (send (panel) refresh-colors!)
        (define fl (folders))
        (send fl select-quietly! (row-for fl "Agenda.md"))
        (define bm (render-bitmap 240 200 (lambda (dc) (send fl paint-to-dc dc 240 200 #:focused? #f))))
        (write-tour-png! (format "sidebar-folders-~a" a) bm)
        (define colors (bitmap-colors bm))
        (check-false (hash-ref colors "#FFFFFF" #f) "no white boxes")
        (check-equal? (dominant-color bm) (token-hex 'bench a))
        (check-true (>= (ink-contrast bm (token-hex 'bench a)) 4.5))
        (define-values (x y w h) (apply values (bench-slot-rect (slot-for fl (send fl get-selected)))))
        (for ([px '(0 1)])
          (check-equal? (bitmap-pixel-hex bm px (+ y (/ h 2))) (token-hex 'accent a)
                        "the selected row has the 2 px accent marker at the sidebar's left edge"))
        (check-not-equal? (bitmap-pixel-hex bm 3 (+ y (/ h 2))) (token-hex 'accent a) "only 2 px of it")
        (check-equal? (bitmap-pixel-hex bm 200 (+ y 2)) (token-hex 'bench-hover a)
                      "a subtle bench-hover fill across the selected row")
        (check-true (>= (ink-contrast (render-bitmap 150 (inexact->exact (floor (- h 2)))
                                                     (lambda (dc) (send dc set-origin 0 (- 1 y))
                                                       (send fl paint-to-dc dc 240 200 #:focused? #f)))
                                      (token-hex 'bench-hover a))
                        4.5)
                    "the selected label reads on it")
        (define other (slot-for fl (row-for fl "data.csv")))
        (check-equal? (bitmap-pixel-hex bm 0 (+ (cadr (bench-slot-rect other)) 4)) (token-hex 'bench a)
                      "no marker on other rows")))))

(test-case "keyboard focus on a list shows as an accent ring on the selected row, not only a color"
  (define fl (folders))
  (send fl select-quietly! (row-for fl "Agenda.md"))
  (send fl scroll-by! (- (send fl get-scroll)))        ; the layout's height decides what scrolled into view
  (define-values (x y w h) (apply values (bench-slot-rect (slot-for fl (send fl get-selected)))))
  (define (at focused?) (render-bitmap 240 200 (lambda (dc) (send fl paint-to-dc dc 240 200 #:focused? focused?))))
  (check-equal? (bitmap-pixel-hex (at #t) 120 y) (token-hex 'accent) "ringed while the list has the keyboard")
  (check-not-equal? (bitmap-pixel-hex (at #f) 120 y) (token-hex 'accent) "not otherwise"))

(test-case "disclosure chevrons are the Workbench icons in bench-text, accent on hover"
  (define fl (folders))
  (define row (row-for fl "Clients"))
  (define s (slot-for fl row))
  (define-values (x y w h) (apply values (bench-slot-rect s)))
  (define cx (- (bench-slot-text-x s) 20))   ; the 16 px chevron sits 4 px before the label
  (define (chevron-colors hover)
    ;; the chevron's box only, at 2x so its 1 px strokes cover whole device pixels
    (define crop (render-bitmap 16 (inexact->exact (floor h)) #:scale 2.0
                                (lambda (dc) (send dc set-origin (- cx) (- y))
                                  (draw-bench-list dc 240 200 (send fl get-items) #:hover hover))))
    (bitmap-colors crop))
  (for ([a appearances])
    (with-appearance a
      (lambda ()
        (define rest (chevron-colors #f))
        (check-not-false (hash-ref rest (token-hex 'bench-text a) #f) (format "~a: bench-text at rest" a))
        (check-false (hash-ref rest (token-hex 'accent a) #f))
        (define hovered (chevron-colors row))
        (check-not-false (hash-ref hovered (token-hex 'accent a) #f) (format "~a: accent on hover" a))
        (check-false (hash-ref hovered (token-hex 'bench-text a) #f) "the label is outside the chevron's box")))))

;; ---- one bench surface: no scrollbar gutter, no boxed lists (first live look, 2026-09-26) ----
;; The live window showed a light strip down the right of each list (hierlist kept a vertical
;; scrollbar) and a box around each. The lists are canvases with neither: a gutter or a border
;; would make the client area narrower than the canvas.

(test-case "the lists have no scrollbar gutter or border"
  (send f reflow-container)
  (for ([lst (list (recent) (folders))])
    (define-values (w h) (send lst get-size))
    (define-values (cw ch) (send lst get-client-size))
    (check-true (> w 0))
    (check-equal? cw w (format "~a: the whole width is list, no gutter down the right" (if (eq? lst (recent)) "Recent" "Folders")))
    (check-equal? ch h "no border box")))

(test-case "a list taller than its space scrolls with the wheel and keeps the selection in view"
  (define fr (new frame% [label "t"] [width 240] [height 120]))       ; never shown
  (define lst (new bench-list% [parent fr]))
  (for ([k 30]) (add-bench-row! lst (format "Note ~a.md" k) (list 'file k)))
  (send fr reflow-container)
  (define-values (cw ch) (send lst get-client-size))
  (check-true (> (send lst content-height) ch 1) "(the rows overflow)")
  (send lst on-char (new key-event% [key-code 'end]))
  (check-equal? (bench-row-label (send lst get-selected)) "Note 29.md")
  (check-true (> (send lst get-scroll) 0) "scrolled down to the last row")
  (define s (findf (lambda (s) (eq? (bench-slot-row s) (send lst get-selected))) (send lst current-slots)))
  (check-true (<= (+ (cadr (bench-slot-rect s)) (cadddr (bench-slot-rect s))) (+ (send lst get-scroll) ch)) "in view")
  (define before (send lst get-scroll))
  (send lst on-char (new key-event% [key-code 'wheel-up]))
  (check-true (< (send lst get-scroll) before) "the wheel scrolls")
  (send lst on-char (new key-event% [key-code 'home]))
  (check-= (send lst get-scroll) 0 0 "back at the top")
  (define bm (render-bitmap 240 ch (lambda (dc) (send lst paint-to-dc dc 240 ch #:focused? #f))))
  (check-equal? (bitmap-pixel-hex bm 237 2) (token-hex 'bench-rule) "a thin bench-rule thumb, not a native scrollbar"))

;; Every bench, ink and moss color has as much green as blue; the OS highlight and hierlist's
;; old arrows are blue. A pixel clearly bluer than it is green is one of those.
(define (blue-pixels bm)
  (for/list ([c (in-hash-keys (bitmap-colors bm))]
             #:when (let ([n (string->number (substring c 1) 16)])
                      (> (modulo n 256) (+ 8 (modulo (quotient n 256) 256)))))
    c))

;; The sidebar as it reads top to bottom (filter row, Recent, Folders), rendered headless: every
;; pixel column is bench, rule or ink, never white or the OS panel grey.
(define (render-sidebar w h #:scale [scale 1.0])
  (define rh (send (recent) min-height))
  (render-bitmap
   w h
   (lambda (dc)
     (define y 0)
     (define (at! height draw)
       (send dc set-origin 0 y)
       (send dc set-clipping-rect 0 0 w (max 1 height))
       (draw)
       (send dc set-clipping-region #f)
       (set! y (+ y height)))
     (at! 36 (lambda () (draw-filter-row dc w 36 #:shortcut "⇧⌘O")))
     (at! 26 (lambda () (draw-section-header dc w 26 "Recent" #:rule? #f)))
     (at! rh (lambda () (send (recent) paint-to-dc dc w rh #:focused? #f)))
     (at! 26 (lambda () (draw-section-header dc w 26 "Folders")))
     (define fh (- h y))
     (at! fh (lambda () (send (folders) paint-to-dc dc w fh #:focused? #f)))
     (send dc set-origin 0 0))
   #:scale scale))

(test-case "the whole sidebar is one bench: no white column, sections split by bench-rule lines"
  ;; as a person would look at it: a subfolder open, the current note selected
  (define fl (folders))
  (send (row-for fl "Clients") open)
  (send fl select-quietly! (row-for fl "Agenda.md"))
  (for ([a appearances])
    (with-appearance a
      (lambda ()
        (send (panel) refresh-colors!)
        (define bm (render-sidebar 240 420))
        (write-tour-png! (format "sidebar-~a" a) bm)
        (check-false (hash-ref (bitmap-colors bm) "#FFFFFF" #f) "no white anywhere")
        (check-equal? (blue-pixels bm) '() "no blue anywhere: not the OS highlight, not hierlist's arrows")
        (for ([x (in-list '(1 120 230))])
          (check-equal? (bitmap-pixel-hex bm x 418) (token-hex 'bench a)
                        (format "~a: column ~a is bench to the bottom" a x)))
        (check-equal? (bitmap-pixel-hex bm 238 (+ 36 26 (send (recent) min-height)))
                      (token-hex 'bench-rule a) "a bench-rule line, full width, between Recent and Folders"))))
  (send (row-for fl "Clients") close))

;; ---- Recent is as tall as its rows (the first build cut its last row in half) -------------

(test-case "Recent fits every row, up to the ten it shows, and never cuts one off"
  (define more (build-path dir "More"))
  (make-directory* more)
  (for ([k (in-range 12)])
    (define p (build-path more (format "Recent ~a.md" k)))
    (display-to-file "x" p #:exists 'replace)
    (open-file! p))
  (send (panel) refresh-recent!)
  (send f reflow-container)
  (define rl (recent))
  (define slots (send rl current-slots))
  (check-equal? (length slots) 10 "the sidebar's cap")
  (define-values (cw ch) (send rl get-client-size))
  (check-true (>= ch (send rl content-height)) "the list got the height its rows need")
  (for ([s (in-list slots)])
    (define-values (x y w h) (apply values (bench-slot-rect s)))
    (check-true (<= (+ y h) ch) (format "~a is not clipped" (bench-row-label (bench-slot-row s)))))
  (check-= (send rl content-height) (send rl min-height) 1 "sized from the layout that paints it")
  (send rl on-char (new key-event% [key-code 'wheel-down]))
  (check-equal? (send rl get-scroll) 0 "and it never scrolls")
  ;; rendered: the last row's text is whole, with bench below it
  (define rh (send rl min-height))
  (define bm (render-bitmap 240 rh (lambda (dc) (send rl paint-to-dc dc 240 rh #:focused? #f))))
  (for ([x (in-range 0 240 7)])
    (check-equal? (bitmap-pixel-hex bm x (- rh 1)) (token-hex 'bench) "the bottom edge is bench, no text cut by it"))
  (close-all!)
  (clear-recent-files!)
  (send (panel) refresh-recent!))

;; ---- one Recent at a time (first live look: the sidebar and the start screen both showed it) ----

(test-case "the start screen lists Recent only while the sidebar is hidden"
  (close-all!)
  (check-true (start-screen-shown?))
  (define (start-kinds) (map sv-item-kind (send (main-start-panel) current-items 800 600)))
  (check-true (sidebar-shown?))
  (check-false (memq 'heading (start-kinds)) "the sidebar's Recent is the one list")
  (run-command 'toggle-library)
  (check-false (sidebar-shown?))
  (check-not-false (memq 'heading (start-kinds)) "with the sidebar hidden, the start screen has it")
  (run-command 'toggle-library)
  (check-false (memq 'heading (start-kinds))))

;; ---- platform alignment (2026-10-10): the brand's 2 px focus, rounded field, header weight ----
;; docs/UI-DESIGN.md 1.4: one set of list metrics in layout.rkt, denser on macOS than Windows.

(require (only-in "../rackmac/ui/layout.rkt" focus-width list-inset list-chevron-left list-chevron
                  list-chevron-gap list-indent list-row-pad)
         (only-in "../rackmac/platform.rkt" current-platform))

(test-case "the keyboard focus ring is 2 px (the brand's stroke-focus), inside the row"
  (define fl (folders))
  (send fl select-quietly! (row-for fl "Agenda.md"))
  (send fl scroll-by! (- (send fl get-scroll)))
  (define-values (x y w h) (apply values (bench-slot-rect (slot-for fl (send fl get-selected)))))
  (define bm (render-bitmap 240 200 (lambda (dc) (send fl paint-to-dc dc 240 200 #:focused? #t))))
  (check-equal? focus-width 2)
  (for ([dy (in-range focus-width)])
    (check-equal? (bitmap-pixel-hex bm 120 (+ y dy)) (token-hex 'accent) (format "row ~a of the ring" dy)))
  (check-equal? (bitmap-pixel-hex bm 120 (+ y focus-width)) (token-hex 'bench-hover) "then the fill: no thicker"))

(test-case "the filter row is a rounded field with the search glyph before its label"
  (define bm (render-bitmap 240 36 (lambda (dc) (draw-filter-row dc 240 36 #:shortcut "⇧⌘O"))))
  (check-equal? (bitmap-pixel-hex bm 8 6) (token-hex 'bench) "the box's corner is rounded away")
  (check-equal? (bitmap-pixel-hex bm 8 18) (token-hex 'bench-rule) "its left edge is the rule")
  ;; the glyph's box only (between the field's edge and the label), at 2x so strokes land
  (define glyph (render-bitmap 14 14 #:scale 2.0
                               (lambda (dc) (send dc set-origin -16 -11) (draw-filter-row dc 240 36 #:shortcut "⇧⌘O"))))
  (check-true (>= (ink-contrast glyph (token-hex 'bench)) 4.5) "something is drawn there, in readable ink"))

(test-case "section labels are the small UI font in a medium weight, never bold"
  (check-eq? (send header-font get-weight) 'medium)
  (check-equal? (send header-font get-size) (send small-control-font get-size)))

(test-case "list metrics come from layout.rkt: flat text at the inset, tree text after the chevron gutter"
  (define rl (recent))
  (define fl (folders))
  (define flat (car (send rl current-slots 240)))
  (check-equal? (bench-slot-text-x flat) list-inset)
  (define root (slot-for fl (row-for fl "Notes")))
  (check-equal? (bench-slot-text-x root) (+ list-chevron-left list-chevron list-chevron-gap))
  (define child (slot-for fl (row-for fl "Clients")))
  (check-equal? (- (bench-slot-text-x child) (bench-slot-text-x root)) list-indent "one level deeper")
  (for ([s (in-list (send fl current-slots 240))])
    (check-equal? (modulo (bench-slot-text-x s) 4) 0 (format "~a sits on the 4 px grid" (bench-row-label (bench-slot-row s))))))

(test-case "rows are denser on macOS than on Windows, from the same layout"
  (define dc (new bitmap-dc% [bitmap (make-bitmap 10 10)]))
  (define (row-height)
    (define-values (slots total) (layout-bench-rows (send (recent) get-items) 240 dc #:flat? #t))
    (cadddr (bench-slot-rect (car slots))))
  (define mac (parameterize ([current-platform 'mac]) (row-height)))
  (define win (parameterize ([current-platform 'windows]) (row-height)))
  (check-equal? (parameterize ([current-platform 'mac]) (list-row-pad)) 4)
  (check-equal? (parameterize ([current-platform 'windows]) (list-row-pad)) 6)
  (check-= (- win mac) 4 0 "4 px taller on Windows (2 px above and below)"))
