#lang racket/base
;; The hooks Rackmac itself runs, with their arguments and when they run (docs/PLATFORM-DESIGN.md
;; §9.2, M7): the table an extension reads to know what it can add a function to with `add-hook!`.
;; A feature's hooks are its own (hardening item 2): an extension declares each hook it runs with `declare-hook!`,
;; and the entry goes when it unloads. tests/seam-test.rkt checks both against every `(run-hook '...)`.
;; "Public" hooks are for extensions; the rest are how the core's parts talk, and may change without notice.
(require "owner.rkt")
(provide core-hooks hook-names hook-description hook-public? hook-owner hook-argument-count declare-hook!)   ; rackmac/api adds contracts

;; name, arguments, public?, when it runs
(define core-hooks
  '((after-command (name) #t "after a command runs (name: the command's symbol)")
    (before-command (name) #t "before a command runs")
    (command-stopped (name) #t "a command was stopped (the Stop window): its document goes back to how it was before it ran")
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
    (headings-changed (document) #t "a document's headings changed (the Outline follows them)")
    (annotations-changed (document) #t "a document's comments or suggestions changed")
    (panels-changed () #t "a panel was registered or removed")
    (window-activated () #t "the window came to the front")
    (main-window-changed () #f "another main window became the current one: frame.rkt's main-* accessors answer for it now")
    (text-copied (document text) #t "text was copied (Clipboard History records it)")
    ;; the three launch points (fast-path rule 5): run by app.rkt's main only, never by a test, each in load order
    (launch-enable () #t "launch: the built-ins have loaded, before the window is made: start timers, watchers, trackers")
    (launch-before-extensions () #t "launch: before the person's init.rkt and ext/ load (their code wins)")
    (launch-documents-opened (args) #t "launch: the files named on the command line are open (args: their paths)")
    (extension-load-failed (name message) #f "a built-in extension failed to load; launch goes on")
    (launch-handler-failed (name hook message) #f "a launch-point function raised (name: its extension, or \"the core\"); launch goes on")
    ;; how the core's parts talk to each other
    (context-menu-changed () #f "the context menu registry changed")
    (document-attached (buffer) #f "a document was attached to a tab (attach-document!, rackmac/document-view.rkt)")
    (document-styles-changed () #f "the document styles changed")
    (echo (text) #f "a line for the status bar's message area")
    (focus-editor () #f "the keyboard should go back to the document")
    (keyboard-focus-changed () #f "a list or the document took the keyboard")
    (note-view-changed (buffer) #f "a tab's view switched (Formatted or Source): text-engine/note-view.rkt")
    (status-changed () #f "the status bar should redraw")
    (status-segments-changed () #f "a status bar segment was added or removed")
    (toolbar-changed () #f "the toolbar registry changed")))

;; name -> (list name args public? doc owner). Declaring again replaces; an unload removes only its own entry.
(define declared (make-hasheq))
(define (declare-hook! name args doc #:public? [public? #t])
  (when (assq name core-hooks)
    (raise-arguments-error 'declare-hook! "a core hook is not declared by an extension" "name" name))
  (define e (current-extension))
  (define entry (list name args public? doc (and e (extension-name e))))
  (hash-set! declared name entry)
  (register-undo! 'hook-declaration (lambda () (when (eq? (hash-ref declared name #f) entry) (hash-remove! declared name)))))
(define (hook-names) (append (map car core-hooks) (sort (hash-keys declared) symbol<?)))
(define (entry name) (or (assq name core-hooks) (hash-ref declared name #f)))
;; "the core", the declaring extension's name, or #f for a hook nobody declared.
(define (hook-owner name) (let ([e (entry name)]) (and e (or (and (= (length e) 5) (list-ref e 4)) "the core"))))
;; "(buffer start old-end new-length): the text from ..." or #f for a name the core does not run.
(define (hook-description name)
  (define e (entry name))
  (and e (format "~a: ~a" (cadr e) (cadddr e))))
(define (hook-public? name) (let ([e (entry name)]) (and e (caddr e) #t)))
;; How many arguments the hook's functions are called with, or #f for a name nobody declared.
(define (hook-argument-count name) (let ([e (entry name)]) (and e (length (cadr e)))))
