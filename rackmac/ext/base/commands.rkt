#lang racket/base
;; Built-in commands. They use exactly the public `define-command` that init files use.
;; Bindings follow current desktop conventions, with per-platform layers where macOS
;; and Windows differ (#:keys/mac, #:keys/windows).
(require racket/class racket/list racket/string racket/file racket/path
         "edit-commands.rkt"            ; the editing commands and the helpers below share
         (only-in "../../host.rkt" choose-file set-clipboard-text!)
         "../../command.rkt" "../../keymap.rkt" "../../mode.rkt" "../../hook.rkt" "../../editor.rkt" "../../input.rkt"
         "../../theme.rkt" "../../picker.rkt" "../../window-shell.rkt" "../../saving.rkt" "../../loader-info.rkt" (only-in "../../capabilities.rkt" recent-refusals refusal refusal-description refusal-extension refusal-target refusal-kind grant-capability!) "../../list-search.rkt" "../../quick-open.rkt" "../../platform.rkt" "../../modes.rkt" "../../owner.rkt" "../../fuzzy.rkt"
         "../../fileio.rkt" "../../ui/palette.rkt" "../../settings.rkt" "../../appearance.rkt"
         "../../projection.rkt" "projection-commands.rkt" "../../ui/projection-copy.rkt" "../../document-view.rkt"
         (only-in "../../document.rkt" document-supports?) (only-in "../../buffer.rkt" claimed-engine-language)
         (only-in "../../buffer-api.rkt" call-with-edit-group replace-range! replace-selection! insert-text delete-selection!
                  move-caret! goto-line! set-buffer-text! buffer-word-wrap? set-buffer-word-wrap! buffer-line-text
                  buffer-selected-lines buffer-selection set-buffer-selection! buffer-length buffer-line-count
                  buffer-line-start buffer-line-end buffer-position->line buffer-substring text-engine-buffer?)
         (only-in "../../paste-dispatch.rkt" convert-paste)
         "../../definition-site.rkt" "../../show-definition.rkt" "../../document-kind.rkt" (only-in syntax/location quote-srcloc))
(provide save-buffer! confirm-save-a-copy choose-save-path confirm-quit? palette-items palette-matches command-description
         confirm-discard-changes confirm-save-changes
         builtin-command-names)

;; ---- files ---------------------------------------------------------------

;; #276 lib-new-note: Cmd+N now makes a note (rackmac/library/new-note.rkt); this keeps its
;; old behavior (an empty, mode-less tab, useful for a quick Racket or Python script) reachable
;; under its old symbol, so nothing that calls it by name breaks, moved to Tools and renamed.
(define-command (new-document)
  #:icon "language"
  #:aliases ("new document" "new file" "new tab" "new code file" "new script")
  #:help "Start a new empty code file in a new tab."
  #:title "New Code File…" #:menu "Tools" #:menu-order 21 #:category "Tools"
  #:doc "Create an empty document with no Library folder or file yet -- for a quick script. Notes use New Note instead."
  (set-current-buffer! (new-buffer! "untitled")))

(define-command (open-file)
  #:icon "open"
  #:aliases ("open document" "visit file" "open file")
  #:help "Choose a file on your computer to open in a tab."
  #:title "Open…" #:menu "File" #:menu-order 11 #:keys ("Mod-o")
  #:doc "Choose one or more files to open."
  ;; the host's open panel; it does not block, so the files open when it answers
  (choose-file #f 'open #:title "Open" #:multiple? #t
               (lambda (ps) (when ps (for ([p ps]) (set-current-buffer! (open-file! p)))))))

(define-command (quick-open [path (ask-choice "File" project-file-rows #:describe "a file")])
  #:icon "search"
  #:aliases ("find file in project" "fuzzy open" "go to file")
  #:help "Type part of a file name to open it from the current project."
  #:title "Quick Open…" #:menu "File" #:menu-order 12 #:keys ("Mod-Shift-o")
  #:doc "Fuzzy-find a file under the project root (the enclosing git repo, or the file's folder)."
  (quick-open-fallback! path))

(define-command (save)
  #:when (lambda () (and (document-open?) (not ((projection-in-focus)))
                         (or (send (t) is-modified?) (not (send (t) get-path)))))
  #:icon "save"
  #:aliases ("write file" "save document")
  #:help "Save the document to its file (asks for a name the first time)."
  #:title "Save" #:menu "File" #:menu-order 22 #:keys ("Mod-s")
  #:doc "Write the document to its file, asking for a name if it has none."
  (if ((projection-in-focus)) (message list-save-note) (save-buffer! (t))))

(define-command (save-as)
  #:icon "save-as"
  #:aliases ("save a copy" "rename file")
  #:help "Save the document under a new name or location."
  #:when document-open?
  #:title "Save As…" #:menu "File" #:menu-order 23 #:keys ("Mod-Shift-s") #:keys/windows ("F12")
  (save-buffer-as! (t)))

(define-command (close-tab)
  #:icon "close"
  #:aliases ("close document" "close file")
  #:help "Close this tab, asking to save unsaved changes first."
  #:when document-open?
  #:title "Close Tab" #:menu "File" #:menu-order 20 #:keys ("Mod-w") #:keys/windows ("Ctrl-F4")
  #:doc "Close the current document, offering to save unsaved changes."
  (define b (t))
  (when (confirm-close-buffer? b) (kill-buffer! b)))

;; RM-071: the tab context menu's Close, Close Others and Close Tabs to the Right. The tab
;; strip makes the right-clicked tab current before showing the menu (document-tabs% in
;; frame.rkt), so, like Close Tab above, these simply act on (current-buffer).
(define (close-tabs! bs) (for ([b bs]) (when (confirm-close-buffer? b) (kill-buffer! b))))

(define-command (close-other-tabs)
  #:when (lambda () (> (length (visible-buffers)) 1))
  #:icon "close"
  #:aliases ("close other tabs" "close others")
  #:help "Close every open document except this one, asking to save unsaved changes first."
  #:title "Close Other Tabs"
  (close-tabs! (remq (t) (visible-buffers))))

(define-command (close-tabs-to-right)
  #:when (lambda () (define i (index-of (visible-buffers) (t))) (and i (< i (sub1 (length (visible-buffers))))))
  #:icon "close"
  #:aliases ("close tabs to the right" "close right tabs")
  #:help "Close every open document to the right of this one, asking to save unsaved changes first."
  #:title "Close Tabs to the Right"
  (define bs (visible-buffers))
  (define i (index-of bs (t)))
  (when i (close-tabs! (list-tail bs (add1 i)))))

;; RM-071: Copy Path and Reveal in Finder/Explorer. `reveal-argv` (platform.rkt) is factored out (pure, no
;; process started) so tests can check the built command line for both platforms.
(define-command (copy-tab-path)
  #:when (lambda () (and (document-open?) (send (t) get-path) #t))
  #:icon "copy"
  #:aliases ("copy file path" "copy full path")
  #:help "Copy this document's file path to the clipboard."
  #:title "Copy Path"
  (define p (send (t) get-path))
  (when p
    (set-clipboard-text! (path->string p))
    (message "Copied path: ~a" (path->string p))))

(define-command (reveal-in-file-manager)
  #:when (lambda () (and (document-open?) (send (t) get-path) #t))
  #:icon "open"
  #:aliases ("reveal in finder" "show in explorer" "open containing folder" "reveal in explorer")
  #:help "Show this document's file in Finder or File Explorer."
  #:title (if (windows?) "Reveal in File Explorer" "Reveal in Finder")
  (define p (send (t) get-path))
  (when p
    (define argv (reveal-argv p))
    (unless (launch! argv) (message "Could not find ~a to reveal the file." (car argv)))))

(define (cycle-buffer delta)
  (define bs (visible-buffers))
  (define i (or (index-of bs (t)) 0))
  (set-current-buffer! (list-ref bs (modulo (+ i delta) (length bs)))))

(define-command (next-tab)
  #:icon "chevron-right"
  #:aliases ("switch tab" "next document")
  #:help "Switch to the next tab."
  #:when (lambda () (> (length (visible-buffers)) 1))
  #:title "Next Tab" #:menu "File" #:menu-order 30
  #:keys ("Ctrl-Tab") #:keys/mac ("Mod-Alt-Right" "Mod-Shift-]") #:keys/windows ("Ctrl-PageDown")
  (cycle-buffer 1))

(define-command (previous-tab)
  #:icon "chevron-left"
  #:aliases ("prev tab" "previous document")
  #:help "Switch to the previous tab."
  #:when (lambda () (> (length (visible-buffers)) 1))
  #:title "Previous Tab" #:menu "File" #:menu-order 31
  #:keys ("Ctrl-Shift-Tab") #:keys/mac ("Mod-Alt-Left" "Mod-Shift-[") #:keys/windows ("Ctrl-PageUp")
  (cycle-buffer -1))

;; Asks before throwing away unsaved edits. A parameter so tests (and scripts) can answer.
(define confirm-discard-changes
  (make-parameter
   (lambda (b)
     (confirm-prompt "Rackmac" (format "Discard your changes to ~a and reload it from disk?" (send b get-name))
                     "Reload" "Cancel"))))

(define-command (reload-from-disk)
  #:when (lambda () (and (document-open?) (send (t) get-path) #t))
  #:icon "history"
  #:aliases ("revert" "reload file" "discard changes")
  #:help "Read the document again from its file, discarding unsaved changes."
  #:title "Reload from Disk" #:menu "File" #:menu-order 27   ; the HIG's "Revert To" slot, after Export
  (define b (t))
  (cond
    [(not (send b get-path)) (message "~a has not been saved to a file yet." (send b get-name))]
    [(not (file-exists? (send b get-path))) (message "~a no longer exists on disk." (send b get-path))]
    [(and (send b is-modified?) (not ((confirm-discard-changes) b))) (void)]
    ;; 'cannot-open: the file is no longer text Rackmac can show; reload-buffer! said so, the text stays
    [else (when (eq? (reload-buffer! b) #t) (message "Reloaded ~a" (send b get-name)))]))

;; The status bar's line-ending segment (RM-062) opens this; "current" marks what the
;; document already uses so the picker's Detail column shows it.
(define eol-choices '(("\n" . "LF (Unix, macOS)") ("\r\n" . "CRLF (Windows)") ("\r" . "CR (Classic Mac)")))

;; Line Endings' choices, the one in use marked "current". Read each time it asks.
(define (line-ending-rows)
  (define current (send (t) local-ref 'eol "\n"))
  (for/list ([p eol-choices])
    (list (cdr p) (if (equal? (car p) current) "current" "") (car p))))

(define-command (set-line-endings [choice (ask-choice "Line Endings" line-ending-rows #:describe "line endings")])
  #:when text-document?
  #:aliases ("line endings" "convert line endings" "crlf" "eol")
  #:help "Choose which line-ending characters this document is saved with."
  #:title "Line Endings…"
  #:doc "Sets the document-local `eol` used by save; the file is rewritten with it next Save."
  (define b (t))
  (define current (send b local-ref 'eol "\n"))
  (unless (equal? choice current)
    (send b local-set! 'eol choice)
    (send b set-modified #t)
    (run-hook 'status-changed)
    (message "Line endings: ~a (saved on next Save)" (eol-label choice))))

;; The status bar's encoding segment (RM-087) opens this for now; changing the encoding
;; from here is left for a later issue (#87 stays open for "save as UTF-8").
(define-command (show-encoding)
  #:when text-document?
  #:aliases ("file encoding" "character encoding")
  #:help "Show the character encoding this document is saved with."
  #:title "File Encoding"
  (define b (t))
  (message "~a: ~a" (send b get-name) (encoding-label (send b local-ref 'encoding 'utf-8))))

(define-command (save-all)
  #:when (lambda () (pair? (unsaved-buffers)))
  #:icon "save"
  #:aliases ("save everything" "save all documents")
  #:help "Save every open document that has unsaved changes."
  #:title "Save All" #:menu "File" #:menu-order 24   ; ⌥⌘S is Show Library now (#273, the old re-plan S9)
  (define bs (unsaved-buffers))
  (define saved (for/sum ([b bs]) (if (save-buffer! b) 1 0)))
  (message (if (null? bs) "Nothing to save." (format "Saved ~a of ~a document~a." saved (length bs) (if (= 1 (length bs)) "" "s")))))

(define-command (reopen-closed-tab)
  #:icon "history"
  #:aliases ("undo close tab" "restore tab" "reopen tab")
  #:help "Open the tab you closed most recently again."
  #:when (lambda () (pair? (closed-tab-paths)))
  #:title "Reopen Closed Tab" #:menu "File" #:menu-order 21 #:keys ("Mod-Shift-t")
  (unless (reopen-closed-tab!) (message "No closed tabs to reopen.")))

;; Cmd/Ctrl+1 ... 8 go to that tab, and 9 to the last one, as in Chrome.
(for ([n (in-range 1 10)])
  (define name (string->symbol (format "go-to-tab-~a" n)))
  (register-command! name
                     (lambda ()
                       (define bs (visible-buffers))
                       (when (pair? bs)
                         (set-current-buffer! (if (= n 9) (last bs) (list-ref bs (min (sub1 n) (sub1 (length bs))))))))
                     #:title (if (= n 9) "Go to Last Tab" (format "Go to Tab ~a" n))
                     #:aliases (list (format "tab ~a" n) "switch tab")
                     #:help (if (= n 9) "Switch to the last tab." (format "Switch to tab number ~a." n))
                     #:keys (list (format "Mod-~a" n))
                     #:when (lambda () (pair? (visible-buffers)))   ; also from the start screen brought back over tabs
                     #:site (quote-srcloc)))

(define-command (print-document)
  #:icon "print"
  #:aliases ("print" "printout")
  #:help "Print the document."
  #:when document-open?
  #:title "Print…" #:menu "File" #:menu-order 28 #:keys ("Mod-p")   ; last of the group, as in every macOS File menu
  (send (d) print-document!))   ; each kind prints itself: the engine's pages, the .docx view's

(define init-template #<<TEMPLATE
#lang rackmac
;; Rackmac init file. `#lang rackmac` is racket/base plus the whole extension API, so
;; nothing needs requiring. This file loads at startup and on "Reload Extensions"; anything
;; it registers is unloaded and replaced when you reload. Extra files in the `ext/` folder
;; next to this one are loaded after it.
(require racket/date)

(extension-info #:name "My init" #:requires-api 1
                #:doc "Personal customizations.")

;; A command: shows up in the palette (Mod-Shift-P) and can be given a key.
;; Key strings are checked when this file is compiled, so a typo is reported right here.
(define-command (insert-date)
  #:title "Insert Date"
  #:doc "Insert today's date at the cursor."
  (insert-text (date->string (current-date) #t)))

;; (bind-key! "Mod-Shift-i" 'insert-date)

;; Hooks run when things happen:
;; (add-hook! 'after-save (lambda (b) (message "saved ~a" (send b get-name))))
TEMPLATE
  )

;; #289 (menu-tools): these three move off the File/Help menus into Tools > Extensions
;; (rackmac/tools-menu.rkt builds that submenu from the command registry, by name). ⌘, moved
;; to the Settings dialog's `open-settings` already (#291, rackmac/ui/settings-dialog.rkt).
;; #:menu #f keeps them out of the top-level menu loop in frame.rkt while leaving them
;; registered (so the submenu, the palette and #lang rackmac scripts can still run them by name).
(define-command (customize-with-code)
  #:icon "settings"
  #:aliases ("init file" "open init file" "config" "settings file" "customize" "edit as code")
  #:help "Open the file that customizes Rackmac with Racket code."
  #:title "Customize with Code" #:category "Extensions" #:menu #f
  #:doc "Open (creating from a template if needed) the init file that customizes Rackmac."
  (define p (init-file-path))
  (unless (file-exists? p)
    (make-directory* (config-dir))
    (display-to-file init-template p))
  (set-current-buffer! (open-file! p)))

(define-command (reload-init)
  #:icon "extensions"
  #:aliases ("reload init" "reload init file" "reload config")
  #:help "Run your customization files again, replacing what they registered before."
  #:title "Reload Extensions" #:category "Extensions" #:menu #f
  (reload-extensions!))

;; A6 (#656): the person's grant of what a third-party extension was refused (capabilities.rkt). It applies from the
;; extension's next load, so the extensions reload.
(define (refusal-spec)
  (ask-choice "Permission"
              (lambda () (for/list ([r (in-list (recent-refusals))])
                           (list (refusal-description r) (format "~a ~a" (refusal-extension r) (refusal-target r))
                                 (refusal-key r))))
              #:describe "something an extension was refused"))
;; A choice's value is a string (a script or a recording replays it): extension, kind and target, tab-separated
(define (refusal-key r) (format "~a\t~a\t~a" (refusal-extension r) (refusal-kind r) (refusal-target r)))
(define (key->refusal k)
  (define parts (string-split k "\t" #:trim? #f))
  (unless (= 3 (length parts)) (error 'grant-extension-permission "not a refused access: ~s" k))
  (refusal (car parts) (string->symbol (cadr parts)) (caddr parts)))

(define-command (grant-extension-permission [key (refusal-spec)])
  #:icon "extensions"
  #:aliases ("allow extension" "extension permission" "grant permission")
  #:help "Let an extension do something it was refused, such as read a file or reach a host."
  #:title "Grant Extension Permission\u2026" #:category "Extensions" #:menu #f
  (define r (key->refusal key))
  (define target (refusal-target r))
  (define-values (kind what)
    (case (refusal-kind r)
      [(read) (values 'read target)]
      [(write) (values 'write target)]
      [(execute) (values 'program target)]
      [else (values 'network (let ([m (regexp-match #rx"^(.*):[0-9]+$" target)]) (and m (cadr m))))]))
  (cond
    [(not what) (message "Rackmac does not grant an extension a server of its own (~a)." target)]
    [else
     (grant-capability! (refusal-extension r) kind what)
     (message "~a may now ~a ~a." (refusal-extension r)
              (case kind [(read) "read"] [(write) "write"] [(program) "run"] [else "connect to"]) what)
     (reload-extensions!)]))

(define (extension-rows)
  (for/list ([e (in-list (extension-infos))])
    (define n (hash-ref e 'name))
    (list (format "~a" n) (if (builtin-extension? (format "~a" n)) "built in" "yours") (format "~a" n))))

;; Typing never waits (stage A3): an extension that held typing up is offered here, and a person's own is turned off
;; by itself at the third time (loader-info.rkt).
(define-command (turn-off-extension [name (ask-choice "Extension" extension-rows #:describe "an extension")])
  #:icon "extensions"
  #:aliases ("disable extension" "stop extension" "extension is slow")
  #:help "Turn a loaded extension off until Rackmac restarts or Reload Extensions runs."
  #:title "Turn Off Extension" #:category "Extensions" #:menu #f
  (if (turn-off-extension! name)
      (message "~a is off until Rackmac restarts or Reload Extensions runs." name)
      (message "No extension named ~a is loaded." name)))

;; #843: how List Extensions and Explain a Command mark one of the person's files that requires internal modules.
(define uses-internals-label "uses internals, may break on update")

(define-command (list-extensions)
  #:icon "extensions"
  #:aliases ("list packages" "installed extensions" "add-ons")
  #:help "Show which customization files are loaded and what each one added."
  #:title "List Extensions" #:category "Extensions" #:menu #f
  #:doc "Show the loaded extension files and what each registered."
  (define exts (extension-infos))
  (show-text-buffer!
   "Extensions"
   (if (null? exts)
       (format "No extensions loaded.\n\nPut Racket files in ~a (init.rkt) or its ext/ folder.\n"
               (path->string (config-dir)))
       (string-append
        (string-join
         (for/list ([e (in-list exts)])
           (define info (hash-ref e 'meta))
           (format "~a~a~a\n  file: ~a\n  requires API: ~a\n  registered: ~a\n~a"
                   (or (hash-ref info 'name #f) (hash-ref e 'name))
                   (let ([v (hash-ref info 'version #f)]) (if v (format " ~a" v) ""))
                   (if (hash-ref e 'uses-internals? #f) (string-append "  (" uses-internals-label ")") "")
                   (hash-ref e 'path)
                   (or (hash-ref info 'requires-api #f) "unspecified")
                   (let ([c (hash-ref e 'counts)])
                     (format "~a command(s), ~a key binding(s), ~a hook(s), ~a mode(s)~a"
                             (hash-ref c 'command 0) (hash-ref c 'key 0)
                             (hash-ref c 'hook 0) (hash-ref c 'mode 0)
                             (let ([w (hash-ref c 'wrap 0)])
                               (if (zero? w) "" (format ", ~a command change(s)" w)))))
                   (let ([d (hash-ref info 'doc "")]) (if (string=? d "") "" (format "  ~a\n" d)))))
         "\n")
        "\n"))))

(define-command (quit)
  #:icon "x"
  #:aliases ("exit" "close app" "quit application")
  #:help "Close Rackmac, asking to save unsaved changes first."
  #:title "Quit" #:menu "File" #:menu-order 50 #:keys/mac ("Mod-q") #:keys/windows ("Alt-F4")
  (quit-app!))

;; ---- view ----------------------------------------------------------------

(define (restyle!) (run-hook 'theme-changed))

(define-command (zoom-in)
  #:when zoomable-document?
  #:icon "zoom-in"
  #:aliases ("bigger text" "increase font size")
  #:help "Make the text bigger."
  #:title "Zoom In" #:menu "View" #:menu-order 10 #:keys ("Mod-=" "Mod-Shift-=")
  (set-font-size! (add1 font-size)) (run-hook 'theme-changed))
(define-command (zoom-out)
  #:when zoomable-document?
  #:icon "zoom-out"
  #:aliases ("smaller text" "decrease font size")
  #:help "Make the text smaller."
  #:title "Zoom Out" #:menu "View" #:menu-order 11 #:keys ("Mod--")
  (set-font-size! (sub1 font-size)) (run-hook 'theme-changed))
(define-command (zoom-reset)
  #:when zoomable-document?
  #:icon "zoom-reset"
  #:aliases ("reset zoom" "default font size")
  #:help "Return the text to its normal size."
  #:title "Actual Size" #:menu "View" #:menu-order 12 #:keys ("Mod-0")
  (set-font-size! (default-font-size)) (run-hook 'theme-changed))

(define-command (toggle-word-wrap)
  #:when text-document?
  #:icon "wrap"
  #:aliases ("line wrap")
  #:help "Wrap long lines to fit the window, or let them run off the edge."
  #:title "Word Wrap" #:menu "View" #:menu-order 23 #:keys/windows ("Alt-z")   ; a checked item needs no "Toggle"
  #:checked (lambda () (and (text-document?) (buffer-word-wrap? (t))))   ; the menu asks even when it is off
  (define b (t))
  (set-buffer-word-wrap! (not (buffer-word-wrap? b)) b))

(define-command (toggle-toolbar)
  #:aliases ("show toolbar" "hide toolbar")
  #:help "Show or hide the row of buttons above the tabs."
  #:icon "more"
  #:title "Show Toolbar" #:menu "View" #:menu-order 20
  #:when has-toolbar?   ; a window with a toolbar row (Rally's: #836)
  #:checked toolbar-shown?
  (set-toolbar-shown! (not (toolbar-shown?))))

(define-command (toggle-full-screen)
  #:icon "maximize"
  #:aliases ("fullscreen" "maximize")
  #:help "Fill the whole screen with the window, or return to normal."
  #:title "Toggle Full Screen" #:menu "View" #:menu-order 32
  #:keys/mac ("Ctrl-Mod-f") #:keys/windows ("F11")
  #:when has-window-shell?
  (set-full-screen! (not (full-screen?))))

(define-command (toggle-theme)
  #:icon "theme"
  #:aliases ("dark mode" "light mode" "appearance")
  #:help "Switch between the dark and light color themes."
  #:title "Toggle Dark/Light Theme"   ; palette only: the Editor Theme setting is the menu-level control
  ;; Records an explicit choice in the Editor Theme setting (#254), which restyles through
  ;; appearance.rkt; the opposite of what is showing now, whatever the setting was.
  (setting-set! 'editor-theme (if (eq? (current-theme-name) 'dark) 'light 'dark)))

(define-command (show-activity-log)
  #:icon "activity"
  #:aliases ("messages" "show messages" "log" "errors")
  #:help "Open the log of messages and errors."
  #:title "Show Activity Log" #:menu "View" #:menu-order 40
  #:doc "Open the Activity log. Errors from commands, hooks and extensions land here."
  (show-messages!))

;; Each item: (list title shortcut name search-fields category applies?). `category` (RM-030) and
;; `applies?` (#f when the command's #:when says it does not apply here; ui/palette.rkt draws such a
;; row dimmed) sit last, past what pick-item-fields searches, so they never skew ranking (see
;; command.rkt's command-category-label); ui/palette.rkt's #:cells reorders them for display.
;; Order: recents, then the commands that apply to the current document, then the ones whose
;; #:when says they do not (Toggle Comment in a note). fuzzy-filter* sorts stably by score, so
;; this order also settles ties once a query is typed; nothing is left out, every command can
;; still be found and read about by name. The exception is a document that is not a text% (a
;; .docx): most commands are about a text%'s lines and caret and never apply there, so the palette
;; lists only what does; Explain a Command (#:all? #t) still lists everything.
(define (palette-items #:all? [all? #f])
  (define recents (filter values (map find-command (recent-commands))))
  (define others (filter (lambda (c) (not (memq c recents))) (all-commands)))
  (define-values (enabled disabled) (partition command-enabled? others))
  (define ordered (if (or all? (text-document?) (not (document-open?)))   ; the start screen lists everything, too
                      (append recents enabled disabled)
                      (append (filter command-enabled? recents) enabled)))
  (for/list ([c (in-list ordered)])
    (list (command-title c) (or (command-shortcut (command-name c)) "") (command-name c)
          (command-search-fields c) (command-category-label c) (and (command-enabled? c) #t))))

;; What typing `q` in the palette finds, best first. (The palette dialog uses the same text.)
(define (palette-matches q)
  (map caddr (fuzzy-filter* q (palette-items) pick-item-fields)))

(define-command (command-palette)
  #:icon "palette"
  #:aliases ("run command" "search commands")
  #:help "Search every command by name and run it."
  #:title "Command Palette…" #:menu "View" #:menu-order 50 #:keys ("Mod-Shift-p") #:keys/windows ("Alt-q")
  #:doc "Search every command by its name, an alias or its shortcut. Recently used commands come first."
  ;; The chosen command and the values it asked for in the palette's own field (docs/COMMAND-ARGS-DESIGN.md).
  (define choice (palette-pick "Command Palette" (palette-items) #:ask-arguments? #t))
  (run-hook 'focus-editor)
  (when choice (apply run-command/safe choice)))

;; Set Language's choices: each major mode, its name and what it is for. Read each time it asks.
(define (language-rows)
  (for/list ([m (all-modes 'major)])
    (list (mode-display-name (mode-name m)) (mode-doc m) (mode-name m))))
(define-command (set-language [choice (ask-choice "Language" language-rows #:describe "a Language")])
  #:when text-document?                ; a document a model owns keeps the Language that reads it
  #:icon "language"
  #:aliases ("language mode" "change language" "syntax")
  #:help "Choose what kind of document this is, for coloring and shortcuts."
  #:title "Set Language…" #:menu "View" #:menu-order 51
  (send (t) set-mode! choice))

;; ---- tools ---------------------------------------------------------------

(define (current-line-text b)
  (let-values ([(sel-start sel-end) (buffer-selection b)])
    (line-text b (buffer-position->line sel-start b))))

(define-command (run-selection)
  #:when runnable-language?
  #:icon "run"
  #:aliases ("evaluate selection" "evaluate" "run code")
  #:help "Run the selected Racket code, or the current line."
  #:title "Run Selection" #:menu "Tools" #:menu-order 10
  #:keys ("Mod-Enter") #:key-keymap code-keymap
  #:doc "Evaluate the selected Racket code (or the current line) in the running editor."
  (define b (t))
  (cond
    [(not (runs-in-app? b)) (message "Run is not available in this Language.")]
    [else
     (define code (let ([s (selection-string b)]) (if (string=? s "") (current-line-text b) s)))
     (define r (eval-string code))
     (message "~a" (if (string=? r "") "(no output)" r))]))

(define-command (run-document)
  #:when runnable-language?
  #:icon "run-all"
  #:aliases ("evaluate document" "run file")
  #:help "Run the whole document as Racket code."
  #:title "Run Document" #:menu "Tools" #:menu-order 11
  #:keys ("Mod-Shift-Enter") #:key-keymap code-keymap
  (cond
    [(not (runs-in-app? (t))) (message "Run is not available in this Language.")]
    [else
     (define r (eval-string (buffer-string)))
     (message "~a" (if (string=? r "") "Evaluated document" r))]))

;; ---- help ----------------------------------------------------------------

(define (show-text-buffer! name text)
  (define b (or (for/first ([x (all-buffers)] #:when (equal? (send x get-name) name)) x)
                (new-buffer! name)))
  (set-buffer-text! text b)
  (send b set-shown! #t)
  (set-current-buffer! b))

(define-command (describe-key)
  #:icon "keyboard"
  #:aliases ("help key" "which command is this key")
  #:help "Press a key to see which command it runs."
  #:title "What Does This Key Do?" #:menu "Help" #:menu-order 10
  #:doc "Press a key to see which command it runs."
  (request-describe-key!))

;; RM-039: a searchable, filterable dialog grouped by category, showing both platforms'
;; shortcuts (ui/palette.rkt's cheat-sheet-pick, built on cheatsheet.rkt's shortcut-rows).
;; Enter runs the selected command. Keeps the "Keyboard Shortcuts" title and the F1 shortcut
;; that list-keybindings (below) used to have.
(define-command (show-cheat-sheet)
  #:icon "keyboard"
  #:aliases ("list keybindings" "keybindings" "shortcuts" "cheat sheet")
  #:help "Search every shortcut, grouped by category, for both platforms."
  #:keys/windows ("F1") #:title "Keyboard Shortcuts" #:menu "Help" #:menu-order 11
  #:doc "A searchable list of every default shortcut on macOS and Windows, grouped by category. Enter runs the selected command."
  (define choice (cheat-sheet-pick))
  (run-hook 'focus-editor)
  (when choice (run-command/safe choice)))

;; The same information as plain text, for copying or searching in an editor. Keeps its
;; symbol (scripts and key bindings may refer to it) now that show-cheat-sheet, above, is the
;; searchable dialog Help > Keyboard Shortcuts opens.
(define-command (list-keybindings)
  #:icon "keyboard"
  #:aliases ("shortcuts as text" "export shortcuts" "plain text shortcuts")
  #:help "List every shortcut as plain text."
  #:title "Shortcuts as Text" #:menu "Help" #:menu-order 15
  (define (title-of name) (let ([c (find-command name)]) (if c (command-title c) (symbol->string name))))
  (define rows
    (sort (for/list ([b (keymap-bindings global-keymap)])
            (cons (key-sequence->string (car b)) (cadr b)))
          string-ci<? #:key (lambda (r) (title-of (cdr r)))))
  (show-text-buffer!
   "Shortcuts as Text"
   (string-append "Keyboard shortcuts\n\n"
                  (string-join (for/list ([r rows])
                                 (format "~a  ~a" (~pad (car r) 16)
                                         (let ([c (find-command (cdr r))]) (if c (command-title c) (cdr r)))))
                               "\n")
                  "\n")))

(define (~pad s n) (string-append s (make-string (max 1 (- n (string-length s))) #\space)))

(define (command-description name)
  (define c (find-command name))
  (string-append
   (format "~a  (~a)\n\n" (command-title c) (command-name c))
   (if (string=? (command-help c) "") "" (string-append (command-help c) "\n\n"))
   (if (null? (command-aliases c)) "" (format "Also known as: ~a\n" (string-join (command-aliases c) ", ")))
   (format "Shortcut: ~a\n" (or (command-shortcut name) "none"))
   (let ([asks (command-asks-for c)]) (if (string=? asks "") "" (format "Asks for: ~a\n" asks)))
   (let ([loc (definition-site 'command name)]) (if loc (format "Defined in ~a\n" (site-label loc)) ""))
   (let ([who (command-owner-name name)])
     (if (and who (extension-uses-internals? who)) (format "Defined by ~a (~a)\n" who uses-internals-label) ""))
   (string-append* (for/list ([l (in-list (command-change-labels name))]) (format "Changed by ~a\n" l)))
   (if (string=? (command-doc c) "") "" (string-append "\n" (command-doc c) "\n"))))

;; The palette's footer names where the highlighted command was defined (ui/palette.rkt).
(command-site-label (lambda (name) (let ([loc (definition-site 'command name)]) (and loc (site-label loc)))))

(define-command (describe-command)
  #:icon "help"
  #:aliases ("describe command" "explain command" "help command")
  #:help "Read what a command does."
  #:title "Explain a Command…" #:menu "Help" #:menu-order 12
  (define choice (palette-pick "Describe Command" (palette-items #:all? #t)))
  (when choice (show-text-buffer! "Help" (command-description choice))))

;; Menu items cannot carry a right-click menu, so this is a command's Show Definition
;; (#916 (old text-first surfaces design §5)): pick a command, open the file it was defined in at its
;; line (Rackmac's own source read-only), or say where it is built in.
(define-command (show-command-definition)
  #:icon "help"
  #:aliases ("go to command definition" "where is this command defined" "command source")
  #:help "Open the file a command was defined in, at its line."
  #:title "Show Definition of a Command…" #:menu #f
  (define choice (palette-pick "Show Definition" (palette-items #:all? #t)))
  (when choice (show-definition-of 'command choice #:also (command-changes-sentence choice))))

(define-command (about)
  #:icon "info"
  #:aliases ("version")
  #:help "Show information about Rackmac."
  #:title "About Rackmac" #:menu "Help" #:menu-order 20
  (message "Rackmac: a notes and documents editor scripted in Racket. Commands: ~a"
           (length (all-commands))))

;; The places the app offers a command (command.rkt's roles, hardening item 7): Base fills three of them.
(register-command-role! 'app-about 'about)
(register-command-role! 'palette 'command-palette)
(register-command-role! 'edit-settings 'customize-with-code)

;; Names of every command defined above and in edit-commands.rkt; a test pins this list so a rename cannot slip through.
;; By where each was defined, since the modules required above register commands of their own.
(define (defined-here? name)
  (define loc (definition-site 'command name))
  (define src (and loc (srcloc-source loc)))
  (and (path-string? src) (member (path->string (file-name-from-path src)) '("commands.rkt" "edit-commands.rkt")) #t))
(define builtin-command-names (filter defined-here? (map command-name (all-commands))))
