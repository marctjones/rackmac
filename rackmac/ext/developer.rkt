#lang racket/base
;; Developer Tools: the first pieces of the IDE for writing Rackmac extensions (the developers-and-modes
;; plan, track A; decided by the owner on 2026-12-20: the IDE is an extension, off by default, never in
;; the way of a person working in Markdown and Word).
;;
;; Everything here sits behind one setting, Show the Develop menu (off). While it is off, the Develop
;; menu is not on the bar (a menu with no scope shows only while one of its items is usable) and its
;; commands are dimmed in the palette; Turn On Developer Tools is the one way in.
;;
;; What it gives a developer today:
;;   - New Extension...: a working extension file in the person's extensions folder (<config>/ext/),
;;     with a setting, a command and a hook to start from, opened for editing and already loaded.
;;   - Reload on save: saving a file in that folder reloads the person's extensions, so a change is live
;;     the moment it is saved, as evaluating a defun is in Emacs. A compile error is reported, and the
;;     previous registrations are gone, never half-replaced (the loader's unload-then-load).
;;   - Reload Extensions and Open Extensions Folder on the same menu.
;;
;; Written as an outside author would: rackmac/api, the loader's public door (loader-info) and the
;; platform's config folder (tests/developer-test.rkt checks the imports).
(require racket/file racket/path racket/string
         "../api.rkt"                         ; an outside extension writes (require rackmac/api)
         (only-in "../loader-info.rkt" reload-extensions!)
         (only-in "../platform.rkt" config-dir reveal-argv launch!))

(provide extension-slug extension-template extensions-folder extension-file? new-extension!)

(declare-extension! #:name "Developer Tools" #:version "0.1" #:requires-api 1
                    #:doc "The Develop menu: write, reload and try Rackmac extensions. Off until you turn it on.")

(define-setting developer-tools
  #:contract boolean?
  #:default #f
  #:doc "Show the Develop menu, for writing your own Rackmac extensions."
  #:category "Developer Tools"
  #:label "Show the Develop menu")

(define-setting reload-extensions-on-save
  #:contract boolean?
  #:default #t
  #:doc "With the Develop menu on, saving a file in your extensions folder reloads your extensions."
  #:category "Developer Tools"
  #:label "Reload extensions on save")

(define (dev?) (and (setting-ref 'developer-tools) #t))

;; ---- the new extension's file (pure) ---------------------------------------------------------------------

;; "Word Count Goal!" -> "word-count-goal"; #f when nothing usable is left.
(define (extension-slug name)
  (define s (string-trim (regexp-replace* #px"[^a-z0-9]+" (string-downcase name) "-") "-"))
  (and (non-empty-string? s) s))

(define (extension-template name slug)
  (string-append
   "#lang rackmac\n"
   ";; " name ": a Rackmac extension. `#lang rackmac` is racket/base plus the whole extension API.\n"
   ";; Save this file and Rackmac reloads your extensions (Develop > Reload Extensions does it by hand).\n"
   ";; Everything registered here is taken back when the file is reloaded or removed.\n"
   "\n"
   "(extension-info #:name " (format "~s" name) " #:requires-api 1\n"
   "                #:doc \"What this extension does, in one sentence.\")\n"
   "\n"
   ";; A setting: shows up in Settings under its #:category, with a plain-words #:label.\n"
   "(define-setting " slug "-greeting\n"
   "  #:contract string?\n"
   "  #:default \"Hello from " name "\"\n"
   "  #:doc \"The message the Say Hello command shows.\"\n"
   "  #:category " (format "~s" name) "\n"
   "  #:label \"Greeting\")\n"
   "\n"
   ";; A command: in the palette (Mod-Shift-P) by its #:title, and in a menu with #:menu.\n"
   "(define-command (" slug "-say-hello)\n"
   "  #:title \"" name ": Say Hello\"\n"
   "  #:category " (format "~s" name) "\n"
   "  #:help \"Show this extension's greeting.\"\n"
   "  (message \"~a\" (setting-ref '" slug "-greeting)))\n"
   "\n"
   ";; A hook: runs when something happens. Uncomment to try it.\n"
   ";; (add-hook! 'after-save (lambda (b) (message \"Saved ~a\" (send b get-name))))\n"))

(define (extensions-folder) (build-path (config-dir) "ext"))

;; Is `p` a Racket file the loader runs: init.rkt, or a .rkt file in the extensions folder?
(define (extension-file? p)
  (and p
       (let ([full (simplify-path (path->complete-path p))])
         (and (regexp-match? #rx"[.]rkt$" (path->string full))
              (or (equal? full (simplify-path (path->complete-path (build-path (config-dir) "init.rkt"))))
                  (let ([dir (simplify-path (path->complete-path (extensions-folder)))])
                    (equal? (path-only full) (path->directory-path dir))))))))

;; Makes the extension file (or finds it) and returns its path, or #f for a name with no letters.
(define (new-extension! name)
  (define slug (extension-slug name))
  (cond
    [(not slug) (message "Give the extension a name with letters or digits.") #f]
    [else
     (define p (build-path (extensions-folder) (string-append slug ".rkt")))
     (cond
       [(file-exists? p) (message "~a already exists; opening it." (file-name-from-path p))]
       [else
        (make-directory* (extensions-folder))
        (call-with-atomic-output-file p (lambda (out _tmp) (write-string (extension-template (string-trim name) slug) out)))
        (reload-extensions!)])
     p]))

;; ---- commands --------------------------------------------------------------------------------------------

(define-command (turn-on-developer-tools)
  #:title "Turn On Developer Tools"
  #:aliases ("develop menu" "developer mode" "write an extension" "extension development" "ide")
  #:category "Developer Tools"
  #:help "Show the Develop menu, for writing your own Rackmac extensions."
  #:when (lambda () (not (dev?)))
  (setting-set! 'developer-tools #t)
  (message "The Develop menu is on. Develop > New Extension\u2026 starts one."))

(define-command (turn-off-developer-tools)
  #:title "Turn Off Developer Tools"
  #:menu "Develop" #:menu-order 90
  #:aliases ("hide develop menu" "developer mode off")
  #:category "Developer Tools"
  #:help "Hide the Develop menu again."
  #:when dev?
  (setting-set! 'developer-tools #f))

(define-command (new-extension [name (ask-text "Name of the new extension")])
  #:title "New Extension\u2026"
  #:menu "Develop" #:menu-order 10
  #:icon "extensions"
  #:aliases ("create extension" "new package" "new mode" "scaffold extension")
  #:category "Developer Tools"
  #:help "Start a new extension from a working example, in your extensions folder."
  #:doc "Write <config>/ext/<name>.rkt with a setting, a command and a hook to start from, load it, and open it. Saving it reloads your extensions."
  #:when dev?
  (define p (new-extension! name))
  (when p (set-current-buffer! (open-file! p))))

(define-command (develop-reload-extensions)
  #:title "Reload Extensions"
  #:menu "Develop" #:menu-order 20
  #:icon "extensions"
  #:aliases ("reload my extensions" "eval buffer" "load extension")
  #:category "Developer Tools"
  #:help "Load your extension files again, replacing what they registered before."
  #:when dev?
  (reload-extensions!))

(define-command (open-extensions-folder)
  #:title "Show Extensions Folder"
  #:menu "Develop" #:menu-order 21
  #:aliases ("extensions folder" "my extensions" "show extension files")
  #:category "Developer Tools"
  #:help "Open the folder your extension files live in."
  #:when dev?
  (make-directory* (extensions-folder))
  (define argv (reveal-argv (extensions-folder)))
  (unless (launch! argv) (message "Your extensions folder is ~a" (path->string (extensions-folder)))))

;; Reload on save: the live loop. Only for the loader's own files, only with the Develop menu on.
(add-hook! 'after-save
  (lambda (b)
    (when (and (dev?) (setting-ref 'reload-extensions-on-save)
               (text-buffer? b) (extension-file? (buffer-path b)))
      (reload-extensions!))))
