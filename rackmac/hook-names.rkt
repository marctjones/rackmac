#lang racket/base
;; The hooks Rackmac itself runs, with their arguments and when they run (docs/PLATFORM-DESIGN.md
;; §9.2, M7): the table an extension reads to know what it can add a function to with `add-hook!`.
;; tests/seam-test.rkt checks it against every `(run-hook '...)` in rackmac/, so a hook added to the
;; core without a line here fails a test. An extension may still run and add hooks of its own names;
;; this table lists only the core's.
;;
;; Marked "public" are the ones an extension is meant to use; the rest are how the core's own parts
;; talk to each other, listed so nothing is hidden, but they may change without notice.
(provide core-hooks hook-names hook-description hook-public?)

;; name, arguments, public?, when it runs
(define core-hooks
  '((after-command (name) #t "after a command runs (name: the command's symbol)")
    (before-command (name) #t "before a command runs")
    (after-open-file (buffer) #t "after a file opens in a tab")
    (after-reload (buffer) #t "after a tab is reloaded from its file")
    (reload-refused (buffer) #f "a tab's file could not be reloaded: it is no longer a file Rackmac can show; the tab keeps its text")
    (after-save (buffer) #t "after a document is saved")
    (before-close-buffer (buffer) #t "before a tab closes")
    (before-quit () #t "before Rackmac quits")
    (buffers-changed () #t "a tab opened, closed, was renamed or shown")
    (current-buffer-changed (buffer) #t "another tab became the current one")
    (buffer-modified-changed (buffer) #t "a document became modified or saved")
    (changes-discarded (buffer) #t "the person chose to discard a document's unsaved changes")
    (mode-changed (buffer) #t "a document's Language changed")
    (read-only-changed (buffer) #t "a document became read-only or editable")
    (text-changed (buffer) #t "the text changed; a replacement runs it twice (once for the deletion, once for the insertion)")
    (setting-changed (name) #t "a setting's value changed")
    (setting-registered (name) #t "a setting was defined")
    (command-registered (name) #t "a command was defined")
    (mode-registered (name) #t "a Language was defined")
    (theme-changed () #t "the light or dark theme changed")
    (library-changed () #t "a folder or file was added, renamed or removed in a Library folder")
    (library-file-changed (change path root) #t "a file in a Library folder changed outside Rackmac (root: its Library folder)")
    (library-index-changed (paths) #t "the Library index committed changes for these files")
    (headings-changed (document) #t "a document's headings changed (the Outline follows them)")
    (annotations-changed (document) #t "a document's comments or suggestions changed")
    (panels-changed () #t "a panel was registered or removed")
    (window-activated () #t "the window came to the front")
    (main-window-changed () #f "another main window became the current one: frame.rkt's main-* accessors answer for it now")
    (follow-link (buffer target) #t "a link was followed (target: what it points to)")
    (text-copied (document text) #t "text was copied (Clipboard History records it)")
    ;; the three launch points (fast-path rule 5): run by app.rkt's main only, never by a test, each in load order
    (launch-enable () #t "launch: the built-ins have loaded, before the window is made: start timers, watchers, trackers")
    (launch-before-extensions () #t "launch: before the person's init.rkt and ext/ load (their code wins)")
    (launch-documents-opened (args) #t "launch: the files named on the command line are open (args: their paths)")
    (extension-load-failed (name message) #f "a built-in extension failed to load; launch goes on")
    (launch-handler-failed (name hook message) #f "a launch-point function raised (name: its extension, or \"the core\"); launch goes on")
    ;; how the core's parts talk to each other
    (context-menu-changed () #f "the context menu registry changed")
    (docling-show-source-page (editor) #f "Show Source Page should follow the caret")
    (docling-headings-changed (editor) #f "a Docling page's headings may have changed: the Outline refreshes")
    (document-attached (buffer) #f "a document was attached to a tab (attach-document!, rackmac/document-view.rkt)")
    (document-styles-changed () #f "the document styles changed")
    (docx-reprojected (buffer) #f "a .docx tab's text was rebuilt from its model")
    (echo (text) #f "a line for the status bar's message area")
    (external-change-changed (buffer) #f "what Rackmac knows about a file changed on disk changed")
    (focus-editor () #f "the keyboard should go back to the document")
    (keyboard-focus-changed () #f "a list or the document took the keyboard")
    (markdown-view-changed (buffer) #f "a note switched between the Formatted and Source views")
    (note-view-changed (buffer) #f "a tab's view switched (Formatted or Source): text-engine/note-view.rkt")
    (recording-changed () #f "Record Actions started or stopped")
    (reveal-range (document start end) #f "a range should be shown (a fold around it opened)")
    (status-changed () #f "the status bar should redraw")
    (status-segments-changed () #f "a status bar segment was added or removed")
    (toolbar-changed () #f "the toolbar registry changed")))

(define (hook-names) (map car core-hooks))
(define (entry name) (assq name core-hooks))
;; "(buffer start old-end new-length): the text from ..." or #f for a name the core does not run.
(define (hook-description name)
  (define e (entry name))
  (and e (format "~a: ~a" (cadr e) (cadddr e))))
(define (hook-public? name) (let ([e (entry name)]) (and e (caddr e) #t)))
