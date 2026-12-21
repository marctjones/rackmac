#lang racket/base
;; The menus follow the document (docs/UI-DESIGN.md §2.10, "Menus follow the document"): which menus
;; are on the bar and which items are lit, for each kind of tab -- the start screen, a Markdown note
;; (Formatted and Source), plain text, code, a Docling page (Reading and JSON), a .docx, the
;; text-first files, a read-only file, and a list that has the keyboard. Everything goes through the
;; app's window on Rally's headless host (tests/rally-window.rkt): the menu bar built from menu-model.rkt, opened the way the
;; GUI opens it (`on-demand`), and the key dispatcher. Nothing takes focus.
;;
;; Two parts. A table (`varying`) says, for every File/Edit/View/Tools/Help command whose state
;; depends on the tab, the kinds it is lit in; a command that is in neither the table nor `always-on`
;; or `environment` fails the completeness test, so a new menu command forces a decision about its
;; kinds. And a golden per kind: the titles on the bar and the dimmed items of the always-present
;; menus (the items themselves are pinned in tests/menu-snapshot-test.rkt).
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require "engine-test-language.rkt")
(require rackunit racket/class racket/file racket/list racket/runtime-path
         (only-in "../rackmac/start-slot.rkt" show-start-screen!)
         (only-in "../rackmac/menu-registry.rkt" register-menu-group-scope! register-menu-scope! register-submenu!)
         (only-in "../rackmac/buffer-api.rkt" insert-text set-buffer-selection!)
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/list-search.rkt" "../rackmac/command.rkt"
         "../rackmac/projection.rkt" "../rackmac/ext/markdown/md-view.rkt" "../rackmac/document-kind.rkt"
         "../rackmac/input.rkt" "../rackmac/hook.rkt" (only-in "../rackmac/mode.rkt" register-mode!)
         "../rackmac/app.rkt"   ; every feature module, so every menu item that exists is on the bar
         "builtins.rkt"         ; and every built-in extension, since the moved features left app.rkt
         "../rackmac/ext/publishing/main.rkt"   ; Scribble and Pollen: a built-in extension since its move, no longer in app.rkt
         "../rackmac/ext/export/main.rkt")      ; Export as PDF and Word, Import Word: likewise

(define home (make-temporary-file "rackmac-menu-kinds~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define-runtime-path docling-fixtures "data/docling")
(define-runtime-path docx-corpus "../rackmac-docx/tests/corpus")
(define f (open-test-window!))

;; ---- the kinds, as real tabs -----------------------------------------------------------------

(define (close-all!) (for ([b (in-list (visible-buffers))]) (kill-buffer! b)))
(define (show! b) (set-current-buffer! b) b)
(define (copy-fixture dir name)
  (define p (make-temporary-file (string-append "~a-" name) #f home))
  (delete-file p)
  (copy-file (build-path dir name) p)
  p)

(define (start!) (close-all!))
(define (note!) (show! (new-buffer! "note.md" #:mode 'markdown-mode)))
(define (note-source!) (define b (note!)) (set-markdown-view! b 'source) b)
;; a Markdown note whose front matter makes it a slide deck (#740): the Slides commands light up
(define (deck!)
  (define b (show! (new-buffer! "talk.md" #:mode 'markdown-mode)))
  (insert-text "---\nmarp: true\n---\n\n# One\n\n---\n\n# Two\n" b)
  b)
(define (text!) (show! (new-buffer! "plain.txt" #:mode 'text-mode)))
(define (code!) (show! (new-buffer! "code.rkt" #:mode 'racket-mode)))
(define (scribble!) (show! (new-buffer! "doc.scrbl" #:mode 'scribble-mode)))
(define (docling!) (show! (open-file! (copy-fixture docling-fixtures "docx_comments.docx.json"))))
(define (docling-json!) (define b (docling!)) (run-command 'toggle-docling-source) b)
(define (docx!) (show! (open-file! (copy-fixture docx-corpus "pandoc-contract.docx"))))
(define (settings-file!)
  (define p (build-path home "settings.rkt"))
  (display-to-file "#lang rackmac/settings\n" p #:exists 'truncate)
  (show! (open-file! p)))
(define (read-only!)
  (define b (text!))
  (send b set-read-only! "Read-only: this file is locked.")
  b)

;; name -> thunk that makes the tab, then (in the test) is current
(define kinds
  (list (cons 'start start!) (cons 'note note!) (cons 'note-source note-source!) (cons 'deck deck!) (cons 'text text!)
        (cons 'code code!) (cons 'scribble scribble!) (cons 'docling docling!) (cons 'docling-json docling-json!)
        (cons 'docx docx!) (cons 'text-first settings-file!) (cons 'read-only read-only!)))
(define (in-kind! k) (close-all!) ((cdr (assq k kinds))))

;; ---- reading the real menus ------------------------------------------------------------------

(define (top-titles) (for/list ([m (in-list (test-menu-bar))]) (send m get-label)))
;; Opens every top menu the way the GUI does, then asks the item of `name`.
(define (open-menus!) (for ([m (in-list (test-menu-bar))]) (send m on-demand)))
(define (lit? name #:open? [open? #t])
  (when open? (open-menus!))
  (define item (menu-item-for name))
  (and item (send item is-enabled?)))
(define (strip-shortcut s) (regexp-replace #px"(\t.*|  .*)$" s ""))
(define (dimmed title)
  (define m (menu-for-title title))
  (send m on-demand)
  (for/list ([i (in-list (send m get-items))]
             #:when (and (not (not i)) (not #f) (not (send i is-enabled?))
                         (not (regexp-match? #rx"^Open with Docling" (send i get-label)))))
    (strip-shortcut (send i get-label))))

;; ---- the table -------------------------------------------------------------------------------

(define all-kinds '(start note note-source deck text code scribble docling docling-json docx text-first read-only))
(define (except . ks) (filter (lambda (k) (not (memq k ks))) all-kinds))
(define documents (except 'start))
(define text-documents (except 'start 'docx))         ; text behind the tab: not a .docx
;; a .docx takes typing since rd-view-edit (#448), so the rows below add it where typing is what lights them
(define editable-documents (except 'start 'docling-json 'docx 'read-only))
(define line-tool-documents '(note note-source deck text code scribble text-first))   ; editable, not Docling
(define code-documents '(code scribble text-first))
(define on-disk '(docling docling-json docx text-first))     ; the fixtures that have a file (so a path)
;; A Markdown note is in the engine.
(define engine-notes '(note note-source deck))

;; command -> the kinds it is lit in. Commands lit in every kind, the start screen included, are
;; `always-on`; those that depend on the machine rather than the tab are `environment`.

(define varying
  `((close-tab ,documents) (save-as ,documents) (print-document ,documents)
    (reload-from-disk ,on-disk)
    (export-pdf ,text-documents)
    (export-slides-pdf ()) (show-slides ()) (present-slides ())   ; a note whose front matter makes it a deck: none here
    (paste ,(append editable-documents '(docx))) (select-all ,documents)
    (select-line ,text-documents)
    (find ,documents) (find-next ,documents) (find-previous ,documents)
    (replace ,(append editable-documents '(docx)))
    (goto-line ,code-documents)
    (insert-date ,line-tool-documents) (insert-date-time ,line-tool-documents)
    (sort-lines ,line-tool-documents)
    (wrap-to-width ,code-documents) (trim-trailing-whitespace ,code-documents)
    (swap-words ,code-documents) (swap-lines ,code-documents)
    (toggle-comment ,code-documents) (duplicate-line ,code-documents) (delete-line ,code-documents)
    (move-line-up ,code-documents) (move-line-down ,code-documents)
    (indent-lines ,code-documents) (outdent-lines ,code-documents)
    (zoom-in ,text-documents) (zoom-out ,text-documents) (zoom-reset ,text-documents)
    (toggle-word-wrap ,text-documents)
    (toggle-markdown-view (note note-source deck))
    (collapse-section (note note-source deck)) (expand-section (note note-source deck))   ; Markdown notes only
    (show-slides (deck)) (present-slides (deck)) (export-slides-pdf (deck))   ; a note whose front matter makes it a deck (#740)
    (collapse-all-sections ,engine-notes) (expand-all-sections ,engine-notes)   ; a note in the new engine only (F2)
    (toggle-comments ,documents)
    (set-language ,text-documents)
    (run-selection (code)) (run-document (code))        ; not Scribble (its own Preview), not the text-first files
    (show-word-count ,documents)
    (explain-this-spot ,(cons 'start text-documents))   ; Help: a text tab's Language, line and marks
    (time-current-note (docling docling-json text-first))))   ; Tools: a note saved to a file, named by it

(define always-on
  '(new-note open-file quick-open library-search add-library-folder open-settings quit
    toggle-library toggle-full-screen show-activity-log command-palette
    edit-templates new-document open-scratch-pad
    describe-key show-cheat-sheet describe-command list-keybindings about
    quick-capture new-note-of-kind show-notes-by-kind show-note-fields show-today   ; Library features: no tab needed
    start-timer stop-timer show-time-report explain-setting explain-language what-does-this-do))

;; Lit or dimmed by something other than the tab: pandoc on this machine, the Library's folders, the
;; unsaved tabs, the closed ones, a recording, the last command that changed a document (Repeat), the
;; number of tabs, the selection, the caret, a docx's Review state or a Docling page's own commands (the
;; Word/Docling work owns those conditions), or whether the window has a toolbar row (View > Show Toolbar: the
;; Rally window's is #836).
(define environment
  '(import-word export-word remove-library-folder save save-all reopen-closed-tab next-tab previous-tab
    cut copy undo redo repeat new-comment start-recording stop-recording show-start-screen get-pollen
    toggle-docling-labels toggle-toolbar open-recent clear-recent-files-command))

(test-case "every File, Edit, View, Tools and Help command is decided: in the table, always on, or environmental"
  (define decided (append (map car varying) always-on environment))
  (for ([c (in-list (all-commands))]
        #:when (member (command-menu c) '("File" "Edit" "View" "Tools" "Help")))
    (check-not-false (memq (command-name c) decided)
                     (format "~a (~a) has no entry in tests/menu-kinds-test.rkt" (command-name c) (command-menu c)))))

(test-case "the table names real commands, each in one place"
  (define names (append (map car varying) always-on environment))
  (check-equal? (length names) (length (remove-duplicates names)))
  (for ([n (in-list names)]) (check-not-false (find-command n) (format "~a exists" n))))

;; Each kind is built once and every command read from it, so the table costs one pass per kind.
(for ([k (in-list all-kinds)])
  (test-case (format "~a: the table's commands are lit exactly where it says, in the menu and for a key" k)
    (in-kind! k)
    (open-menus!)   ; once for the kind: the tab does not change in this loop, and each opening re-reads every item
    (for ([row (in-list varying)])
      (define name (car row))
      (define expected (and (memq k (cadr row)) #t))
      (check-equal? (lit? name #:open? #f) expected (format "~a in ~a (menu item)" name k))
      (check-equal? (command-enabled? (find-command name)) expected (format "~a in ~a (command)" name k)))
    (for ([name (in-list always-on)])
      (check-true (lit? name #:open? #f) (format "~a stays lit in ~a" name k)))))

;; ---- the bar ---------------------------------------------------------------------------------

(define fixed '("File" "Edit" "View" "Tools" "Help"))

(test-case "File, Edit, View, Tools and Help are on the bar for every kind: dim, do not hide"
  (for ([k (in-list all-kinds)])
    (in-kind! k)
    (for ([t (in-list fixed)]) (check-not-false (member t (top-titles)) (format "~a is on the bar in ~a" t k)))))

(test-case "Format is for Markdown notes and Docling pages; Paragraph for Docling pages only"
  (define (shape k) (in-kind! k) (list (and (member "Format" (top-titles)) #t) (and (member "Paragraph" (top-titles)) #t)))
  (check-equal? (shape 'start) '(#f #f))
  (check-equal? (shape 'note) '(#t #f))
  (check-equal? (shape 'note-source) '(#t #f))
  (check-equal? (shape 'text) '(#f #f))
  (check-equal? (shape 'code) '(#f #f))
  (check-equal? (shape 'scribble) '(#f #f))
  (check-equal? (shape 'docling) '(#t #t))
  (check-equal? (shape 'docling-json) '(#t #f) "the JSON view keeps Format (dimmed) and loses Paragraph")
  (check-equal? (shape 'docx) '(#t #f) "a .docx has Format (#449)")
  (check-equal? (shape 'text-first) '(#f #f))
  (check-equal? (shape 'read-only) '(#f #f)))

(test-case "Cut and Copy need a selection; Cut also needs a document that can change"
  (define (with-selection! b) (insert-text "some words" b) (set-buffer-selection! 0 4 b) b)
  (close-all!)
  (check-false (lit? 'cut)) (check-false (lit? 'copy))
  (for ([k '(note note-source text code scribble text-first)])
    (in-kind! k)
    (check-false (lit? 'cut) (format "~a: nothing selected" k))
    (check-false (lit? 'copy) (format "~a: nothing selected" k))
    (with-selection! (current-buffer))
    (check-true (lit? 'cut) (format "~a: cut" k))
    (check-true (lit? 'copy) (format "~a: copy" k)))
  (in-kind! 'read-only)
  (send (current-buffer) set-read-only! #f)
  (with-selection! (current-buffer))
  (send (current-buffer) set-read-only! "Read-only: this file is locked.")
  (check-false (lit? 'cut) "read-only: cut would change it")
  (check-true (lit? 'copy) "read-only: copy is how text leaves a locked file")
  (in-kind! 'docling-json)
  (set-buffer-selection! 0 4 (current-buffer))     ; the JSON is in the tab's engine document
  (check-false (lit? 'cut))
  (check-true (lit? 'copy)))

(test-case "a read-only Markdown note keeps Format on the bar, with every item dimmed"
  (define b (note!))
  (send b set-read-only! "Read-only: locked.")
  (check-not-false (member "Format" (top-titles)) "a note is still a note")
  (for ([n '(toggle-bold toggle-italic insert-link heading-1 toggle-bulleted-list)])
    (check-false (lit? n) (format "~a dimmed in a read-only note" n)))
  (check-true (lit? 'toggle-markdown-view) "switching to the source still works"))

(test-case "Format's items are lit in a note, Formatted or Source"
  (for ([k '(note note-source)])
    (in-kind! k)
    (for ([n '(toggle-bold toggle-italic insert-link heading-1 toggle-bulleted-list insert-table)])
      (check-true (lit? n) (format "~a lit in ~a" n k)))))

;; ---- goldens: the titles, and what is dimmed, per kind --------------------------------------

(define (dimmed-all) (for/list ([t (in-list fixed)]) (cons t (dimmed t))))
(define (golden k)
  (in-kind! k)
  (list (top-titles) (dimmed-all)))

;; Items that depend on the machine are left out of the goldens (pandoc, folders, history, tabs).
(define volatile-labels
  '("Import Word Document…" "Export to Word…" "Remove Folder…" "Save" "Save All" "Reopen Closed Tab"
    "Next Tab" "Previous Tab" "Undo" "Redo" "Repeat" "New Comment…" "Start Recording" "Stop Recording" "Start Screen"
    "Get Pollen" "Show Structure" "Reload from Disk" "Cut" "Copy" "Paste" "Split" "Close Pane"
    "Open Recent…" "Clear Recent Files"
    "Show Toolbar"))   ; lit when the window has a toolbar row (the Rally window's is #836)
(define (golden/stable k)
  (define g (golden k))
  (list (car g)
        (for/list ([m (in-list (cadr g))])
          (cons (car m) (filter (lambda (l) (not (member l volatile-labels))) (cdr m))))))

(define edit-code-only '("Go to Line…" "Wrap to Width" "Trim Trailing Whitespace" "Swap Words" "Swap Lines"
                         "Toggle Comment" "Duplicate Line" "Delete Line" "Move Line Up" "Move Line Down"
                         "Indent Lines" "Outdent Lines"))
(define edit-document-items '("Select All" "Select Line" "Find…" "Find and Replace…" "Find Next" "Find Previous"
                              "Insert Date" "Insert Date and Time" "Sort Lines"))

;; the Slides items are for a deck only (#740), so they are dimmed in every other kind
(define slides-file '("Export Slides as PDF…"))
(define slides-view '("Show Slides" "Present Slides"))

(test-case "golden: a slide deck -- a note, with the Slides items lit"
  (define g (golden/stable 'deck))
  (check-equal? (car g) '("File" "Edit" "Format" "View" "Tools" "Help"))
  (check-equal? (cdr (assoc "File" (cadr g))) '())
  (check-equal? (cdr (assoc "View" (cadr g))) '()))

(test-case "golden: the start screen -- File, Edit, View, Tools and Help stay, everything about a document dims"
  (define g (golden/stable 'start))
  (check-equal? (car g) fixed)
  (check-equal? (cdr (assoc "File" (cadr g))) (append '("Close Tab" "Save As…" "Export as PDF…" "Print…") slides-file))
  ;; Edit's Spelling and Change Case submenus stand inline on Rally's bar until it nests them (rally#79)
  (check-equal? (cdr (assoc "Edit" (cadr g)))
                (append (take edit-document-items 6) '("Go to Line…" "Check Document Now") (drop edit-document-items 6)
                        (take (remove "Go to Line…" edit-code-only) 4) '("UPPERCASE" "lowercase" "Title Case")
                        (drop (remove "Go to Line…" edit-code-only) 4)))
  (check-equal? (cdr (assoc "View" (cadr g)))
                (append '("Zoom In" "Zoom Out" "Actual Size" "Show Markdown Source" "Word Wrap" "Show Comments" "Collapse Section" "Expand Section" "Collapse All Sections" "Expand All Sections")
                        slides-view '("Set Language…")))
  (check-equal? (cdr (assoc "Tools" (cadr g))) '("Run Selection" "Run Document" "Word Count" "Start Timer on This Note"))
  (check-equal? (cdr (assoc "Help" (cadr g))) '()))

(test-case "golden: a Markdown note, Formatted and Source -- the code editor's lines are dimmed, nothing else"
  (for ([k '(note note-source)])
    (define g (golden/stable k))
    (check-equal? (car g) '("File" "Edit" "Format" "View" "Tools" "Help"))
    (check-equal? (cdr (assoc "File" (cadr g))) slides-file)
    (check-equal? (cdr (assoc "Edit" (cadr g)))
                  edit-code-only
                  (format "~a: the Edit dimmed list" k))
    ;; Collapse All and Expand All Sections fold only a note in the new engine (F2)
    (check-equal? (cdr (assoc "View" (cadr g)))
                  (append (if (null? engine-notes) '("Collapse All Sections" "Expand All Sections") '()) slides-view))
    (check-equal? (cdr (assoc "Tools" (cadr g))) '("Run Selection" "Run Document" "Start Timer on This Note"))))

(test-case "golden: plain text and code"
  (define text (golden/stable 'text))
  (check-equal? (car text) fixed)
  (check-equal? (cdr (assoc "View" (cadr text))) (append '("Show Markdown Source" "Collapse Section" "Expand Section" "Collapse All Sections" "Expand All Sections") slides-view))
  (check-equal? (cdr (assoc "Tools" (cadr text))) '("Run Selection" "Run Document" "Start Timer on This Note"))
  (define code (golden/stable 'code))
  (check-equal? (car code) fixed)
  (check-equal? (cdr (assoc "Edit" (cadr code))) '("Check Document Now") "code is not spell-checked")
  (check-equal? (cdr (assoc "View" (cadr code))) (append '("Show Markdown Source" "Collapse Section" "Expand Section" "Collapse All Sections" "Expand All Sections") slides-view))
  (check-equal? (cdr (assoc "Tools" (cadr code))) '("Start Timer on This Note")))

(test-case "golden: Scribble runs through its Preview, so Run Selection and Run Document are dimmed"
  (define g (golden/stable 'scribble))
  (check-equal? (cdr (assoc "Tools" (cadr g))) '("Run Selection" "Run Document" "Start Timer on This Note")))

(test-case "golden: the text-first files edit like code but are not programs to run"
  (define g (golden/stable 'text-first))
  (check-equal? (car g) fixed)
  (check-equal? (cdr (assoc "Edit" (cadr g))) '("Check Document Now") "nor are they spell-checked")
  (check-equal? (cdr (assoc "Tools" (cadr g))) '("Run Selection" "Run Document")))

(test-case "golden: a Docling page, Reading and JSON"
  (define page (golden/stable 'docling))
  (check-equal? (car page) '("File" "Edit" "Format" "Paragraph" "View" "Tools" "Help"))
  (define json (golden/stable 'docling-json))
  (check-not-false (member "Format" (car json)) "still a page with formatting, so Format stays, dimmed")
  (check-false (member "Paragraph" (car json)) "but its paragraph commands need the page")
  (for ([l '("Insert Date" "Sort Lines" "Find and Replace…")])
    (check-not-false (member l (cdr (assoc "Edit" (cadr json)))) (format "~a dimmed in the JSON view" l))))

(test-case "golden: a Word document takes typing (#448), dims what is not for it, and has a view of its own"
  (define g (golden/stable 'docx))
  (check-equal? (car g) (list "File" "Edit" "Format" "View" "Tools" "Help") "Format joined the bar with #449")
  (for ([l '("Insert Date" "Select Line" "Export as PDF…" "Sort Lines")])
    (check-not-false (member l (apply append (map cdr (cadr g)))) (format "~a dimmed in a .docx" l)))
  (for ([l '("Find…" "Copy" "Select All" "Close Tab" "Print…" "Save As…")])
    (check-false (member l (apply append (map cdr (cadr g)))) (format "~a lit in a .docx" l))))

(test-case "golden: a read-only file dims everything that would change it"
  (define g (golden/stable 'read-only))
  (check-equal? (car g) fixed)
  (for ([l '("Find and Replace…" "Insert Date" "Sort Lines" "Toggle Comment")])
    (check-not-false (member l (cdr (assoc "Edit" (cadr g)))) (format "~a dimmed when read-only" l)))
  (for ([l '("Find…" "Copy" "Select All" "Select Line" "Close Tab")])
    (check-false (member l (apply append (map cdr (cadr g)))) (format "~a lit when read-only" l))))

;; ---- a list that has the keyboard ---------------------------------------------------------------

(define stub-list
  (new (class* object% (list-projection<%>)
         (super-new)
         (define/public (projection-text) "row 1\nrow 2")
         (define/public (projection-title) "Stub list")
         (define/public (projection-selected-text) "row 1")
         (define/public (projection-select-all!) (void))
         (define/public (projection-find! q dir) #t))))

(test-case "a list in focus: Copy, Select All and Find act on it, Save and Replace are not offered"
  (note!)
  (check-true (lit? 'replace))
  (parameterize ([projection-in-focus (lambda () stub-list)])
    (check-true (lit? 'copy))
    (check-true (lit? 'select-all))
    (check-true (lit? 'find))
    (check-false (lit? 'save) "a list is not a file")
    (check-false (lit? 'replace) "Replace changes the document, not the list"))
  (close-all!)
  (parameterize ([projection-in-focus (lambda () stub-list)])
    (check-true (lit? 'copy) "a list can be copied from the start screen too")
    (check-true (lit? 'find))))

;; ---- keys follow the menus (#398) ---------------------------------------------------------------

;; #:mod? holds the host's Mod key: Command on the Mac, Ctrl elsewhere
(define (key-event key-code #:mod? [mod? #f] #:shift? [shift? #f] #:alt? [alt? #f])
  (new fake-key-event% [key-code key-code] [mod-down mod?] [shift-down shift?] [alt-down alt?]))

(test-case "a key bound to a command that does not apply does nothing: ⌘S, ⌘W and ⌘P on the start screen"
  (close-all!)
  (define ran '())
  (define (record name) (set! ran (cons name ran)))
  (add-hook! 'before-command record)
  (define buf (current-buffer))
  (for ([c '(#\s #\w #\p)])
    (check-true (dispatch-key-event buf (key-event c #:mod? #t)) "a ⌘ key that does nothing is still swallowed"))
  (check-equal? ran '() "none of Save, Close Tab or Print ran")
  (remove-hook! 'before-command record))

(test-case "a key for an item dimmed by the kind does nothing there, and runs where the item is lit"
  (define ran '())
  (define (record name) (set! ran (cons name ran)))
  (add-hook! 'before-command record)
  (define n (note!))
  (dispatch-key-event n (key-event #\/ #:mod? #t))
  (check-equal? ran '() "⌘/ is Toggle Comment, dimmed in a note")
  (define c (code!))
  (dispatch-key-event c (key-event #\/ #:mod? #t))
  (check-equal? ran '(toggle-comment) "and runs in a code file")
  (set! ran '())
  (define ro (read-only!))
  (dispatch-key-event ro (key-event #\v #:mod? #t))
  (check-equal? ran '() "⌘V does not paste into a read-only file")
  (remove-hook! 'before-command record))

;; ---- the bar follows the tab ----------------------------------------------------------------------

(test-case "the bar is rebuilt when the tab, the view or the read-only state changes"
  (define n (note!))
  (check-not-false (member "Format" (top-titles)))
  (text!)
  (check-false (member "Format" (top-titles)) "switching tabs")
  (set-current-buffer! n)
  (check-not-false (member "Format" (top-titles)))
  (check-eq? (active-view) 'formatted)
  (run-command 'toggle-markdown-view)
  (check-eq? (active-view) 'source "Show Markdown Source")
  (check-not-false (member "Format" (top-titles)))
  (close-all!)
  (check-false (member "Format" (top-titles)) "the last tab closed: the start screen")
  (check-equal? (active-kind) 'start)
  (note!)
  (check-not-false (member "Format" (top-titles)) "a document opens over the start screen")
  (show-start-screen!)
  (check-false (member "Format" (top-titles)) "Start Screen brought back over an open note")
  (check-false (lit? 'close-tab) "and the note behind it is not what Close Tab would close")
  (check-eq? (active-kind) 'start)
  (check-true (command-enabled? (find-command 'go-to-tab-1)) "the keyboard's way back from the start screen")
  (run-command 'go-to-tab-1)
  (check-eq? (active-kind) 'markdown "⌘1 brings the note back")
  (check-not-false (member "Format" (top-titles))))

(test-case "the palette lists every command on the start screen, the ones that apply first"
  (close-all!)
  (define names (map caddr (palette-items)))
  (check-not-false (memq 'save names) "Save is listed, though dimmed")
  (check-true (< (index-of names 'new-note) (index-of names 'save)) "and ranks after what applies")
  (check-true (< (index-of names 'new-note) (index-of names 'find))))

(test-case "Check Document Now is dimmed on the start screen"
  (close-all!)
  (check-false (command-enabled? (find-command 'check-document-now)))
  (text!)
  (check-true (command-enabled? (find-command 'check-document-now))))

(test-case "the kinds, by name"
  (for ([k '(start note text code scribble docling docx text-first read-only)])
    (in-kind! k)
    (check-eq? (active-kind) (case k [(note) 'markdown] [(scribble) 'code] [(read-only) 'text] [else k]) (format "~a" k))))

(define (snapshot-edit)
  (define m (menu-for-title "Edit"))
  (for/list ([i (in-list (send m get-items))]) (if (not i) "---" (send i get-label))))

(test-case "a group scoped to a kind is hidden elsewhere, separator and all"
  (text!)
  (define before (snapshot-edit))
  (register-menu-group-scope! "Edit" 9 (lambda () (eq? (active-kind) 'docx)))
  (register-command! 'kind-scope-probe void #:title "Kind Scope Probe" #:menu "Edit" #:menu-order 90)
  (check-false (menu-item-for 'kind-scope-probe) "hidden in plain text")
  (check-equal? (snapshot-edit) before)
  (docx!)
  (check-not-false (menu-item-for 'kind-scope-probe) "shown in a .docx"))

;; A Language may name its own kind (define-mode #:kind; PLATFORM-DESIGN §10.3 point 3; #560): its tabs
;; answer it (the built-in Languages name theirs the same way), a child Language inherits it, and a menu scoped to it follows,
;; through register-menu-scope! as the Table menu does. The built-in kinds are not changed by it.
(test-case "a registered kind: active-kind, the menus' shape and a menu scoped to it"
  (register-mode! 'brief-kind-mode #:label "Brief" #:parent 'markdown-mode #:kind 'brief)
  (register-mode! 'short-brief-kind-mode #:label "Short Brief" #:parent 'brief-kind-mode)
  ;; an engine tab of the plain-text kind (not Markdown): enough for the menu checks, which read the
  ;; Language's kind and not the document's styling
  (engine-test-language! 'brief-kind-mode)
  (engine-test-language! 'short-brief-kind-mode)
  (register-menu-scope! "Brief" (lambda () (eq? (active-kind) 'brief)))
  (register-command! 'brief-kind-probe void #:title "Brief Probe" #:menu "Brief" #:menu-order 10
                     #:when (lambda () (eq? (active-kind) 'brief)))
  (close-all!)
  (define b (show! (new-engine-buffer! "x.brief" #:mode 'brief-kind-mode)))
  (check-eq? (registered-kind b) 'brief)
  (check-eq? (active-kind) 'brief "before the built-in list: a child of Markdown, yet not 'markdown")
  (check-false (active-view) "a registered kind has one view, as far as active-view knows")
  (check-equal? (kind-signature) '(brief #f #f))
  (check-not-false (member "Brief" (top-titles)) "its scoped menu is on the bar")
  (check-true (lit? 'brief-kind-probe))
  (close-all!)
  (show! (new-engine-buffer! "y.brief" #:mode 'short-brief-kind-mode))
  (check-eq? (active-kind) 'brief "a child Language inherits it")
  (note!)
  (check-eq? (active-kind) 'markdown "the built-in kinds are unchanged")
  (check-eq? (registered-kind) 'markdown "a built-in kind is registered the same way (hardening 1)")
  (check-false (member "Brief" (top-titles)) "and the menu leaves the bar")
  (start!)
  (check-eq? (active-kind) 'start "no tab: the start screen, whatever is registered"))
