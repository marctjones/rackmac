#lang racket/base
;; The start screen (#277 start-view): what shows in the document area when nothing is open --
;; Rally elements (ui/start-screen.rkt), not a document, so there is never a Scratch Pad to greet a
;; new person (that fallback moved out of rackmac/editor.rkt; #288 makes sure ⌘Return in a note
;; still does nothing). GUI-free: this module holds its setting, its commands and its model; the
;; view registers with the window's start-screen slot (rackmac/start-slot.rkt), and the window
;; shell decides *when* to show it.
(require racket/class racket/list racket/file racket/path racket/contract/base
         "folders.rkt" "recents.rkt" "../../command.rkt" "../../editor.rkt"
         "../../hook.rkt" "../../settings.rkt" "../../platform.rkt"
         (only-in "../../start-slot.rkt" start-screen-shown? show-start-screen!)
         (only-in "../../sidebar-slot.rkt" sidebar-shown?))

(provide maybe-skip-start-screen! start-screen-subtitle
         (contract-out
          [struct start-model ([title string?] [subtitle string?]
                               [actions (listof (cons/c symbol? string?))]
                               [recent (or/c #f (listof (list/c string? string? path-string?)))]
                               [link (or/c #f (cons/c symbol? string?))]
                               [link-detail (or/c #f string?)])]
          [current-start-model (-> start-model?)]
          [empty-recent-text string?]
          [activate-start-recent! (-> path-string? any)]))

;; README-like, not a landing page (the brand): what it is, in plain words, no exclamation.
(define start-screen-subtitle "Notes in plain Markdown files, in folders you choose.")

(define-setting skip-start-screen
  #:contract boolean? #:default #f
  #:doc "Skip the start screen and open your most recent note instead."
  #:category "Startup")

;; With the setting on and nothing open yet, the most recent existing note is opened instead of
;; showing the screen (docs/PRODUCT.md, "The start screen"); with nothing to open, the screen shows anyway.
(define (maybe-skip-start-screen!)
  (when (and (setting-ref 'skip-start-screen) (no-document-open?))
    (define hit (findf (lambda (e) (file-exists? (recent-entry-path e))) (recent-entries)))
    (when hit (set-current-buffer! (open-file! (recent-entry-path hit))))))

;; Launch point (fast-path rule 5): after the files named on the command line, crash recovery's offer (core, first)
;; and the session's restore (priority 20; Library is 30), so "nothing open" sees what those opened. Only at the real
;; launch: a re-run of Library's launch functions (a reload, a late load) finds launch-finished? set and skips nothing.
(add-hook! 'launch-documents-opened
           (lambda (args) (unless (launch-finished?) (maybe-skip-start-screen!))))

;; The Recent list here matches the sidebar's own Recent section (the old UI design §2.1 (git history) and docs/PRODUCT.md, "The start screen")
;; and shows only while the sidebar is hidden (see "the screen" below):
;; the last 10, and only ones still on disk (a moved or deleted file would otherwise open to an
;; error the moment someone double-clicks it).
(define recent-shown-count 10)
(define (existing-recents)
  (filter (lambda (e) (file-exists? (recent-entry-path e))) (recent-entries recent-shown-count)))

;; ---- Get Started note ------------------------------------------------------------------
;; Bundled with the app (this string), materialized into a real file on first use -- the same
;; pattern rackmac/commands.rkt's `customize-with-code` uses for its init template -- so it is
;; an ordinary note a person can edit, not a read-only resource inside the app.
(define getting-started-text #<<TEXT
# Getting Started with Rackmac

Welcome. This is a real note in your Library -- try editing it, then save your changes.

- [ ] Type `#` at the start of a line to make a heading, like the one above
- [ ] Write a plain paragraph here
- [ ] Add a folder to your Library from File > Add Folder...
- [ ] Create another note with New Note
- [ ] Save this note once you have made a change

This file is plain Markdown. Open it in any other editor, or a colleague's, and it reads
exactly the same.
TEXT
  )

(define (getting-started-path)
  (define folder (or (selected-library-folder) (path->string (config-dir))))
  (build-path folder "Getting started.md"))

(define-command (open-getting-started)
  #:icon "book"
  #:aliases ("get started" "getting started" "tutorial" "show me around")
  #:help "Open a short note that teaches the basics of Rackmac."
  #:title "Get Started"
  (define p (getting-started-path))
  (unless (file-exists? p)
    (make-directory* (let-values ([(base n d?) (split-path p)]) base))
    (display-to-file getting-started-text p))
  (set-current-buffer! (open-file! p)))

(define-command (show-start-screen)
  #:icon "book"
  #:aliases ("start screen" "show start screen" "welcome screen")
  #:help "Show the start screen again."
  #:when (lambda () (not (start-screen-shown?)))   ; dimmed while it is already up
  #:title "Start Screen" #:menu "Help" #:menu-order 13
  (show-start-screen!))

;; ---- the screen's model ---------------------------------------------------------------
;; What the start screen shows, as data (ui/start-screen.rkt draws it with Rally and says what a click
;; does). Recent shows here only while the Library sidebar is hidden. With the sidebar showing, its own
;; Recent section is the one list of recent notes, beside this screen; two copies of the same list side
;; by side read as a mistake. With the sidebar hidden, this screen is the only way back to a recent note
;; without a menu, so the list comes back.

;; subtitle: string. actions: (listof (cons command-name label)). recent: #f (not shown) or a list of
;; (list label folder path). link: (cons command-name label) or #f; link-detail: string or #f.
(struct start-model (title subtitle actions recent link link-detail) #:transparent)

(define empty-recent-text "Notes you open appear here.")

;; New from Template (#353) is a fourth action rather than a list of every template on the
;; screen itself: the screen's actions are equal buttons in one row (ui/start-screen.rkt),
;; with no room for an unknown-length list of them, so this opens the same template picker
;; the palette uses (rackmac/templates.rkt's new-from-template command). Labeled "From
;; Template…" here, shorter than the command's own "New from Template…" title, so it fits the
;; box: with four equal actions in the 520px column, each is ~121px wide at normal-control-font,
;; and "New from Template…" alone measures wider than that and would spill past the box.
(define (start-actions)
  (list (cons 'new-note "New Note") (cons 'add-library-folder "Add Folder…") (cons 'open-file "Open…")
        (cons 'new-from-template "From Template…")))

(define (current-start-model)
  (define items (existing-recents))
  (start-model "Rackmac" start-screen-subtitle (start-actions)
               (and (not (sidebar-shown?))
                    (for/list ([e (in-list items)])
                      (list (entry-label e items) (folder-label (recent-entry-path e)) (recent-entry-path e))))
               (cons 'open-getting-started "Get Started")
               "a short note that shows what Rackmac does"))

;; The folder a recent note is in, by name ("Notes", "Acme"): enough to tell two apart.
(define (folder-label p)
  (define-values (dir file must-dir?) (split-path (simplify-path (path->complete-path p))))
  (define-values (up name d?) (if (path? dir) (split-path dir) (values #f #f #f)))
  (if (path? name) (path->string name) ""))

(define (activate-start-recent! p)
  (if (file-exists? p)
      (set-current-buffer! (open-file! p))
      (message "~a is no longer there." (path->string (file-name-from-path p)))))

;; The startup smoke's check of the bundled Getting Started note (its text lives in the app, not in a file beside it;
;; hardening item 11: the Library's own check). It writes the note into the Library as the Get Started button does.
(require (only-in "../../smoke-registry.rkt" register-smoke-check!) (only-in "../../buffer-caret.rkt" buffer-text)
         (only-in racket/string string-prefix?))
(register-smoke-check! "getting-started"
  (lambda ()
    (run-command 'open-getting-started)
    (define b (current-buffer))
    (list (string-prefix? (buffer-text b) "# Getting Started with Rackmac") (format "~a" (send b get-path)))))
