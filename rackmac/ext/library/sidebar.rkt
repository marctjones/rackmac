#lang racket/base
;; The Library sidebar (#273 lib-sidebar; docs/UI-DESIGN.md S2.1): the filter row, Recent and
;; Folders beside the tabs, View > Show Library (⌥⌘S, Apple Notes' Show Folders), and the
;; right-click actions from the context registry's `library` group. The painted widgets live
;; in rackmac/ui/sidebar.rkt (option (a) of #331: the bench, with painted lists); this
;; module fills them from the Library (folders.rkt) and the recent-files store (recents.rkt),
;; and registers the panel with rackmac/frame.rkt, which only places it and shows or hides it.
;; Below Folders, in the sidebar's lower half (§2.1, §2.5), the Outline (#298) shows the current
;; document's headings; its data comes from rackmac/library/outline.rkt and its painted list from
;; rackmac/ui/outline.rkt (headings are never foldable, so it is not another bench-list%).
;;
;; Sections from extensions (PLATFORM-DESIGN §10.2, gap G2, the smallest host): a panel registered
;; with `#:place 'sidebar` (rackmac/panel.rkt) and a list view is a section here, between Folders and
;; the Outline, in registration order: a header with the panel's title that collapses (keyed by the
;; panel's name in `library-collapsed-sections`), and its rows in the same painted list as the
;; Outline (ui/outline.rkt), one line per row (cells joined by two spaces; children indented), or
;; the view's #:empty text. Return, a click or a double-click runs the panel's default action on the
;; row. Rows are asked for again after each hook the view's #:refresh-on names and whenever the
;; sidebar refreshes. A section comes and goes with its panel ('panels-changed), so it unloads with
;; its extension. Not yet (§10.2 items 2-5): other actions, a context menu, #:order, and drawing
;; with bench-table% (panels.rkt's make-sidebar-panel-view, still unused here).
;;
;; Refresh: a rescan when the window is activated, after our own saves and after our own file
;; actions, and on 'library-changed from rackmac/library/watch.rkt (#303) when something
;; outside Rackmac adds, renames or removes a file or folder.
(require racket/class racket/gui/base racket/list racket/path racket/file racket/string
         "folders.rkt" "recents.rkt" "open-recent.rkt" "outline.rkt"
         "linked-from.rkt"                             ; #305 Linked From
         "../../panel.rkt"                                ; 'sidebar panels: extension sections
         "../../command.rkt" "../../editor.rkt" "../../frame.rkt" "../../hook.rkt"
         "../../settings.rkt" "../../platform.rkt" "../../input.rkt" "../../context-menu.rkt" "../../owner.rkt"
         "ui/sidebar.rkt" "../../ui/bench-list.rkt" "ui/outline.rkt" "../../ui/context-menu.rkt" "../../buffer-caret.rkt")
(provide sidebar-panel% library-tree-extensions folder-children library-row-label
         library-context-groups library-target set-library-target!
         confirm-delete-permanently? move-to-trash-runner trash-argv
         empty-library-text)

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

;; The file kinds the Folders tree shows (docs/UI-DESIGN.md S2.1); a setting shows all files.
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
     (eq? 1 (message-box/custom "Rackmac"
                                (format "Rackmac could not move \"~a\" to the Trash. Delete it permanently? This cannot be undone." name)
                                "Delete" "Cancel" #f (ui-parent) '(default=2 caution) 2)))))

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
  (send the-clipboard set-clipboard-string (target-path) (current-milliseconds))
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

;; ---- the panel ----------------------------------------------------------------------------

(define recent-shown-count 10)

;; A section hosted for a 'sidebar panel: its panel, header, list and the hooks it added (name . proc).
(struct hosted (name panel header list [hooks #:mutable]))

(define sidebar-panel%
  (class horizontal-panel%
    (init [width (setting-ref 'library-width)])
    (super-new [spacing 0] [border 0] [min-width width] [stretchable-width #f])

    (define column (new vertical-panel% [parent this] [spacing 0] [border 0]))
    (new rule-column% [parent this])

    (define filter-row (new filter-row% [parent column]
                            [on-activate (lambda () (run-command/safe 'quick-open))]))
    (define recent-header (new section-header% [parent column] [label "Recent"]
                               [on-toggle (lambda () (toggle-section! 'recent))]))
    (define recent-list (new bench-list% [parent column] [fit-to-rows? #t]
                             [on-activate (lambda (i how) (activate! i how))]
                             [on-context (lambda (i x y) (context! recent-list i x y))]
                             [on-selected (lambda (i) (note-target! i))]))
    (send recent-list set-no-sublists #t)
    (send recent-list stretchable-height #f)
    (define folders-header (new section-header% [parent column] [label "Folders"]
                                [on-toggle (lambda () (toggle-section! 'folders))]))
    (define folders-list (new bench-list% [parent column]
                              [on-activate (lambda (i how) (activate! i how))]
                              [on-context (lambda (i x y) (context! folders-list i x y))]
                              [on-opened (lambda (i) (folder-opened! i))]
                              [on-closed (lambda (i) (folder-closed! i))]
                              [on-selected (lambda (i) (note-target! i))]))
    ;; Outline (#298): the current document's headings, below Folders (docs/UI-DESIGN.md §2.1's
    ;; lower half, shared with the future Backlinks panel). A flat, depth-indented list --
    ;; headings are never foldable, so this is ui/outline.rkt's own list, not another bench-list%.
    (define outline-header (new section-header% [parent column] [label "Outline"]
                                [on-toggle (lambda () (toggle-section! 'outline))]))
    (define outline-list (new outline-list% [parent column]
                              [on-activate (lambda (r how) (outline-activate! r))]))

    ;; Linked From (#305): the notes that link to this one. A painted list of its own, like the
    ;; Outline, kept short (it scrolls) so the Outline keeps the room. Tags (#296) is now an
    ;; extension's section (rackmac/ext/tags.rkt), hosted below.
    (define linked-header (new section-header% [parent column] [label "Linked From"]
                               [on-toggle (lambda () (toggle-section! 'linked-from))]))
    (define linked-list (new outline-list% [parent column]
                             [on-activate (lambda (r how) (let ([d (outline-row-data r)]) (when d (open-linked! d))))]))
    (send linked-list stretchable-height #f)

    ;; ---- sections from 'sidebar panels (the host; see the header) ----
    ;; In registration order (hosted, below the class).
    (define sections '())
    (define/public (hosted-section-names) (map hosted-name sections))
    (define/public (get-section-list name)
      (define h (findf (lambda (h) (eq? (hosted-name h) name)) sections))
      (and h (hosted-list h)))
    ;; Tags kept its accessor (tests, tools): the hosted Tags section's list, or #f before it loads.
    (define/public (get-tags-list) (get-section-list 'tags))

    (define (make-section p)
      (define name (panel-name p))
      (define header (new section-header% [parent column] [label (panel-title p)]
                          [on-toggle (lambda () (toggle-section! name))]))
      (define h #f)
      (define lst (new outline-list% [parent column]
                       [on-activate (lambda (r how) (let ([pr (outline-row-data r)]) (when pr (run-default! h pr))))]))
      (send lst stretchable-height #f)
      (set! h (hosted name p header lst '()))
      (set-hosted-hooks! h (for/list ([hook (in-list (view-refresh-on (panel-view p)))])
                             (define proc (lambda args (refresh-section! h)))
                             (add-panel-hook! hook proc)
                             (cons hook proc)))
      h)
    (define (drop-section! h)
      (for ([n+p (in-list (hosted-hooks h))]) (remove-panel-hook! (car n+p) (cdr n+p)))
      ;; taken out of the column for good (a collapsed list is already out of it; never re-added)
      (send column change-children (lambda (cs) (remq* (list (hosted-header h) (hosted-list h)) cs))))

    ;; The sections, made to match the registered 'sidebar panels that have a list view.
    (define/public (sync-sections!)
      (define wanted (filter (lambda (p) (eq? (view-kind (panel-view p)) 'list)) (panels-for-place 'sidebar)))
      (define keep (for/list ([p (in-list wanted)])
                     (or (findf (lambda (h) (eq? (hosted-panel h) p)) sections) (make-section p))))
      (for ([h (in-list sections)] #:unless (memq h keep)) (drop-section! h))
      (define fresh (filter (lambda (h) (not (memq h sections))) keep))
      (set! sections keep)
      (layout-sections!)
      (for ([h (in-list fresh)]) (refresh-section! h)))

    (define (refresh-section! h)
      (define v (panel-view (hosted-panel h)))
      (define rows (with-handlers ([exn:fail? (lambda (e) (report-error! (hosted-name h) e) '())]) ((view-rows v))))
      (send (hosted-list h) set-rows!
            (if (null? rows)
                (list (empty-outline-row (view-empty v)))
                (for/list ([d+r (in-list (flatten-rows rows))])
                  (heading-row (add1 (car d+r)) (string-join (row-cells (cdr d+r)) "  ") (cdr d+r)))))
      (fit-short! (hosted-list h)))
    (define/public (refresh-sections!) (for-each refresh-section! sections))

    (define (run-default! h r)
      (define a (findf panel-action-default? (panel-actions (hosted-panel h))))
      (when (and a ((panel-action-enabled? a) r))
        (with-handlers ([exn:fail? (lambda (e) (report-error! (hosted-name h) e))])
          ((panel-action-proc a) r))))
    (define/public (get-linked-list) linked-list)
    (define/public (get-filter-row) filter-row)
    (define/public (get-recent-list) recent-list)
    (define/public (get-folders-list) folders-list)
    (define/public (get-outline-list) outline-list)

    ;; ---- sections: collapse by clicking the header; the state persists ----
    (define (collapsed? s) (memq s (setting-ref 'library-collapsed-sections)))
    (define/public (toggle-section! s)
      (define now (setting-ref 'library-collapsed-sections))
      (setting-set! 'library-collapsed-sections (if (memq s now) (remq s now) (cons s now)))
      (layout-sections!))
    (define (layout-sections!)
      (send recent-header set-collapsed! (and (collapsed? 'recent) #t))
      (send folders-header set-collapsed! (and (collapsed? 'folders) #t))
      (send outline-header set-collapsed! (and (collapsed? 'outline) #t))
      (for ([h (in-list sections)]) (send (hosted-header h) set-collapsed! (and (collapsed? (hosted-name h)) #t)))
      (send linked-header set-collapsed! (and (collapsed? 'linked-from) #t))
      (send column change-children
            (lambda (cs) (append (list filter-row recent-header)
                                 (if (collapsed? 'recent) '() (list recent-list))
                                 (list folders-header)
                                 (if (collapsed? 'folders) '() (list folders-list))
                                 (append* (for/list ([h (in-list sections)])
                                            (cons (hosted-header h)
                                                  (if (collapsed? (hosted-name h)) '() (list (hosted-list h))))))
                                 (list outline-header)
                                 (if (collapsed? 'outline) '() (list outline-list))
                                 (list linked-header)
                                 (if (collapsed? 'linked-from) '() (list linked-list))))))

    ;; ---- activation ----
    ;; A mouse activation runs after the list has finished handling the click: opening a file
    ;; rebuilds Recent (buffers-changed), which must not delete the row the list is still
    ;; dispatching the click to.
    (define (activate! i how)
      (if (memq how '(click double))
          (queue-callback (lambda () (activate-now! i how)) #f)
          (activate-now! i how)))
    (define (activate-now! i how)
      (define d (bench-row-data i))
      (case (and d (car d))
        [(file)
         (define p (cadr d))
         (cond
           [(file-exists? p) (set-current-buffer! (open-file! p))]
           [else (message "~a is no longer there." (base-name p)) (refresh-all!)])]
        [(folder root)
         (when (memq how '(double key)) (send i toggle-open/closed))]
        [(add-folder) (run-command/safe 'add-library-folder)]
        [(missing) (message "~a was not found. Check that it is connected, or remove it with Remove Folder…." (cadr d))]
        [else (void)]))

    (define (note-target! i)
      (define d (and i (bench-row-data i)))
      (set-library-target! (and d (memq (car d) '(file folder root)) d)))

    ;; ---- Outline (#298): the current document's headings ----
    ;; A click or Enter moves the caret there and scrolls it into view; the sidebar keeps the
    ;; keyboard (rackmac/library/outline.rkt's jump-to-heading!), like Find (ui/find-bar.rkt).
    (define (outline-activate! r)
      (define h (outline-row-data r))
      (when h (jump-to-heading! (current-buffer) h)))

    (define/public (refresh-outline!)
      (send outline-list set-rows! (outline-rows-for (current-buffer))))

    ;; Tags and Linked From read the Library index, which the worker keeps current: they are rebuilt
    ;; when it announces a change ('library-index-changed, after a save has been indexed) and when
    ;; the open document changes. Never run from a keystroke, so typing does not query.
    (define max-short-list 90)           ; points: a list taller than this scrolls
    (define (fit-short! lst)
      (send lst min-height (min max-short-list (max 1 (inexact->exact (ceiling (send lst content-height)))))))
    (define/public (refresh-linked!)
      (define b (current-buffer))
      (define p (and b (send b get-path)))
      (send linked-list set-rows!
            (if p
                (linked-from-rows (path->string (simplify-path (path->complete-path p))))
                (list (empty-outline-row "Not saved yet."))))
      (fit-short! linked-list))
    (define/public (refresh-index-sections!) (refresh-sections!) (refresh-linked!))

    ;; The Outline's selection follows the caret's section (docs/UI-DESIGN.md §2.5), the same
    ;; idea as Recent/Folders following the open document.
    (define/public (follow-caret!)
      (define b (current-buffer))
      ;; It runs on every caret move ('status-changed), so it reads the rows the Outline already
      ;; holds, refreshed with the headings, and never asks the document (a Markdown note's headings
      ;; come from its structure, which on text% may mean a parse).
      (define row (row-at-caret (send outline-list all-rows)
                                (let ([sel (and b (buffer-selection-or-false b))]) (if sel (car sel) 0))))
      (when row (send outline-list select-quietly! row)))

    ;; Right-click: the row under the pointer is selected (by the list) and becomes the target.
    (define (context! lst i x y)
      (note-target! i)
      (when (library-target)
        (send lst popup-menu (build-popup-menu (library-context-groups)) x y)))

    ;; ---- Recent ----
    (define/public (refresh-recent!)
      (define es (filter (lambda (e) (file-exists? (recent-entry-path e))) (recent-entries recent-shown-count)))
      (send recent-list clear-rows!)
      (cond
        [(null? es) (add-bench-row! recent-list "Notes you open appear here." #f #:selectable? #f)]
        [else
         (for ([e (in-list es)])
           (define label (entry-label e es))
           (add-bench-row! recent-list (string-append (if (modified-path? (recent-entry-path e)) "• " "") label)
                           (list 'file (recent-entry-path e))))])
      (send recent-list fit-height!)
      (follow-current!))

    ;; ---- Folders (lazily filled: a folder's rows are made when it is first opened) ----
    (define expanded (make-hash))    ; path-key -> #t for every open folder row
    (define filled (make-hasheq))    ; folder item -> #t once its children exist
    (define folder-items (make-hash)) ; path-key -> item, for every row made so far

    (define (folder-opened! i)
      (define d (bench-row-data i))
      (hash-set! expanded (path-key (cadr d)) #t)
      (unless (hash-ref filled i #f)
        (hash-set! filled i #t)
        (fill-folder! i (cadr d))))
    (define (folder-closed! i)
      (hash-remove! expanded (path-key (cadr (bench-row-data i)))))

    (define (fill-folder! item dir)
      (define-values (dirs files) (folder-children dir))
      (for ([d (in-list dirs)])
        (hash-set! folder-items (path-key d)
                   (add-bench-row! item (base-name d) (list 'folder (path->string d)) #:folder? #t)))
      (for ([f (in-list files)])
        (hash-set! folder-items (path-key f)
                   (add-bench-row! item (library-row-label f) (list 'file (path->string f))))))

    (define shown-roots (make-hash))   ; path-key -> #t for every Library folder shown so far
    (define/public (refresh-folders!)
      (define keep-selected (let ([i (send folders-list get-selected)]) (and i (bench-row-data i))))
      (define roots (library-folder-paths))
      ;; A Library folder starts open the first time it appears (at launch, or when added);
      ;; after that it stays however the person left it.
      (define root-keys (map path-key roots))
      (for ([k (in-list (hash-keys shown-roots))] #:unless (member k root-keys))
        (hash-remove! shown-roots k))                  ; removed: opens again if re-added
      (for ([r (in-list roots)] #:unless (hash-ref shown-roots (path-key r) #f))
        (hash-set! shown-roots (path-key r) #t)
        (hash-set! expanded (path-key r) #t))
      (define reopen (sort (hash-keys expanded) < #:key string-length))   ; parents first
      (send folders-list clear-rows!)
      (hash-clear! filled)
      (hash-clear! folder-items)
      (hash-clear! expanded)
      (cond
        [(null? roots)
         (add-bench-row! folders-list empty-library-text #f #:selectable? #f #:wrap? #t)
         (add-bench-row! folders-list "Add Folder…" (list 'add-folder))]
        [else
         (for ([r (in-list roots)])
           (define exists? (directory-exists? r))
           (define label (if exists? (base-name r) (format "~a (not found)" (base-name r))))
           (define item (if exists?
                            (add-bench-row! folders-list label (list 'root r) #:folder? #t)
                            (add-bench-row! folders-list label (list 'missing r))))
           (hash-set! folder-items (path-key r) item))
         (for ([k (in-list reopen)])
           (define i (hash-ref folder-items k #f))
           (when (and i (send i is-folder?)) (send i open)))])
      ;; keep the selection on the same path if it is still there
      (define again (and keep-selected (hash-ref folder-items (path-key (cadr keep-selected)) #f)))
      (if again (send folders-list select-quietly! again) (follow-current!)))

    ;; Rows whose document gained or lost unsaved changes get "•" (or lose it).
    (define/public (refresh-modified!)
      (for ([(k i) (in-hash folder-items)])
        (define d (bench-row-data i))
        (when (and d (eq? (car d) 'file))
          (define want (library-row-label (cadr d)))
          (unless (equal? want (bench-row-label i))
            (set-bench-row-label! i want))))
      (send folders-list restyle-selection!)
      (refresh-recent!))

    ;; The selection follows the current document, so a click on another row always opens it.
    (define/public (follow-current!)
      (define b (current-buffer))
      (define p (and b (send b get-path)))
      (define key (and p (path-key p)))
      (define (find-in lst)
        (and key (for/first ([i (in-list (send lst all-rows))]
                             #:when (let ([d (bench-row-data i)])
                                      (and d (eq? (car d) 'file) (equal? (path-key (cadr d)) key))))
                   i)))
      (define r (find-in recent-list))
      (unless (eq? r (send recent-list get-selected)) (send recent-list select-quietly! r))
      (define f (and key (hash-ref folder-items key #f)))
      (when (and f (not (eq? f (send folders-list get-selected))))
        (send folders-list select-quietly! f)))

    (define/public (refresh-all!) (refresh-folders!) (refresh-recent!) (refresh-outline!) (refresh-index-sections!))

    (define/public (refresh-colors!)
      (for ([c (list* filter-row recent-header folders-header outline-header linked-header (map hosted-header sections))])
        (send c refresh))
      (send recent-list refresh-colors!)
      (send folders-list refresh-colors!)
      (send outline-list refresh-colors!)
      (for ([h (in-list sections)]) (send (hosted-list h) refresh-colors!))
      (send linked-list refresh-colors!)
      (refresh))
    (inherit refresh)

    ;; ---- keyboard ----
    ;; Tab: filter row -> Recent -> Folders -> the document; Shift+Tab goes back. Escape returns
    ;; to the document. Return opens the selected row (a folder opens or closes). ⌘-shortcuts
    ;; (⌘N, ⇧⌘O, ⌥⌘S...) go through the document's keymap as they would from the editor, since
    ;; key events otherwise only dispatch through the focused editor canvas.
    (define/public (focus-order)
      (append (list filter-row)
              (if (collapsed? 'recent) '() (list recent-list))
              (if (collapsed? 'folders) '() (list folders-list))
              (for/list ([h (in-list sections)] #:unless (collapsed? (hosted-name h))) (hosted-list h))
              (if (collapsed? 'outline) '() (list outline-list))
              (if (collapsed? 'linked-from) '() (list linked-list))))
    (define/public (next-focus from shift?)
      (define order (focus-order))
      (define idx (index-of order from))
      (cond
        [(not idx) (if shift? 'document (car order))]
        [shift? (if (zero? idx) 'document (list-ref order (sub1 idx)))]
        [(= idx (sub1 (length order))) 'document]
        [else (list-ref order (add1 idx))]))
    (define (move-focus! target)
      (if (eq? target 'document) (run-hook 'focus-editor) (send target focus)))
    (define/public (focus-filter!) (send filter-row focus))

    (define/override (on-subwindow-char receiver e)
      (define code (send e get-key-code))
      (define mod? (if (mac?) (send e get-meta-down) (send e get-control-down)))
      (cond
        [(and (eqv? code #\tab) (not mod?) (not (send e get-alt-down)))
         (move-focus! (next-focus receiver (send e get-shift-down)))
         #t]
        [(eq? code 'escape) (move-focus! 'document) #t]
        [(and (or (is-a? receiver bench-list%) (is-a? receiver outline-list%))
              (memq code '(#\return #\newline numpad-enter)))
         (send receiver activate-selected!)
         #t]
        [(and mod? (not (memq code '(up down left right home end release))))
         (or (dispatch-key-event (current-buffer) e) (super on-subwindow-char receiver e))]
        [else (super on-subwindow-char receiver e)]))

    (sync-sections!)
    (refresh-all!)))

;; ---- Show Library -------------------------------------------------------------------------

(define-command (toggle-library)
  #:icon "book"
  #:aliases ("show library" "hide library" "show sidebar" "hide sidebar" "show folders" "library")
  #:help "Show or hide the Library beside your documents."
  #:title "Show Library" #:menu "View" #:menu-order 21 #:keys/mac ("Mod-Alt-s")
  #:checked sidebar-shown?
  (define on? (not (sidebar-shown?)))
  (setting-set! 'show-library on?)
  (set-sidebar-shown! on?)
  ;; Showing it puts the keyboard in it (the filter row), so the Library is reachable without
  ;; a mouse; hiding it gives the keyboard back to the document.
  (if on?
      (let ([s (main-sidebar)]) (when s (send s focus-filter!)))
      (run-hook 'focus-editor)))

;; ---- wiring -------------------------------------------------------------------------------

;; The frame runs the builder below when it builds the window, with no extension current, so the hooks it (and a
;; section) adds record no undo of their own. They are kept here, and an undo registered while the Library loads
;; removes them, so unloading the Library leaves no hook calling into its panel (fast path: registrations take owner
;; undo). The built panel itself stays in the window until the frame's slots learn to drop it (hardening item 3).
(define panel-hooks '())   ; (cons hook-name proc), newest first
(define (add-panel-hook! name proc #:priority [priority 0])
  (add-hook! name proc #:priority priority)
  (set! panel-hooks (cons (cons name proc) panel-hooks)))
(define (remove-panel-hook! name proc)
  (remove-hook! name proc)
  (set! panel-hooks (filter (lambda (n+p) (not (eq? (cdr n+p) proc))) panel-hooks)))
(register-undo! 'sidebar-hooks
                (lambda () (for ([n+p (in-list panel-hooks)]) (remove-hook! (car n+p) (cdr n+p))) (set! panel-hooks '())))

(register-sidebar!
 (lambda (parent)
   (define panel (new sidebar-panel% [parent parent]))
   (add-panel-hook! 'window-activated (lambda () (send panel refresh-all!)))
   (add-panel-hook! 'library-changed (lambda () (send panel refresh-all!)))
   ;; below recents.rkt's own after-save (priority 0), so Recent already has the save
   (add-panel-hook! 'after-save (lambda (b) (send panel refresh-all!)) #:priority -5)
   (add-panel-hook! 'buffers-changed (lambda () (send panel refresh-modified!)))
   (add-panel-hook! 'buffer-modified-changed (lambda (b) (send panel refresh-modified!)))
   (add-panel-hook! 'current-buffer-changed (lambda (b) (send panel follow-current!)))
   ;; The Outline (#298): rebuilds after every restyle -- the whole document (open, Language
   ;; change) or just the edited region (md-restyle-region) -- and when the current document
   ;; changes; its selection follows the caret on every move.
   ;; 'headings-changed relays each Language's own headings hook (rackmac/headings.rkt).
   (add-panel-hook! 'headings-changed (lambda (b) (when (eq? b (current-buffer)) (send panel refresh-outline!))))
   (add-panel-hook! 'current-buffer-changed (lambda (b) (send panel refresh-outline!)))
   (add-panel-hook! 'current-buffer-changed (lambda (b) (send panel refresh-linked!)))
   (add-panel-hook! 'library-index-changed (lambda (paths) (send panel refresh-linked!)))   ; #305; sections have their own #:refresh-on
   (add-panel-hook! 'panels-changed (lambda () (send panel sync-sections!)))                ; G2: sections come and go with panels
   (add-panel-hook! 'status-changed (lambda () (send panel follow-caret!)))
   (add-panel-hook! 'setting-changed (lambda (name)
                                 (when (memq name '(library-folders library-show-all-files))
                                   (send panel refresh-all!))))
   (add-panel-hook! 'theme-changed (lambda () (send panel refresh-colors!)))
   (values panel (setting-ref 'show-library))))
