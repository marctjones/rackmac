#lang racket/base
;; #lang rackmac: the module language, extension ownership/unloading, compile-time checks,
;; and the restriction of extensions to the public API.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file racket/port racket/string racket/list racket/runtime-path
         "../rackmac/command.rkt" "../rackmac/eval.rkt"
         "../rackmac/editor.rkt" "../rackmac/keymap.rkt" "../rackmac/hook.rkt"
         "../rackmac/owner.rkt"
         (only-in (submod "../rackmac/eval.rkt" for-tests) embedded-prefix core-name))

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))
(define private-app (path->string (build-path root "rackmac" "app.rkt")))   ; rule 1: app.rkt is on the private list

(define dir (make-temporary-file "rackmac-lang~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define ext-dir (build-path dir "ext"))

(define (write! path . lines) (make-parent-directory* path) (display-to-file (string-append* lines) path #:exists 'truncate))
(define (write-init! . lines) (apply write! (build-path dir "init.rkt") lines))
(define (write-ext! name . lines) (apply write! (build-path ext-dir name) lines))
(define (clean!)
  (when (file-exists? (build-path dir "init.rkt")) (delete-file (build-path dir "init.rkt")))
  (when (directory-exists? ext-dir) (delete-directory/files ext-dir)))

(define last-echo #f)
(add-hook! 'echo (lambda (s) (set! last-echo s)))
(define (reload!) (set! last-echo #f) (load-init!) last-echo)
;; the user's extensions: the built-in ones (rackmac/ext) load first, every time, and are not these tests' business
(define (user-extensions) (filter (lambda (e) (not (member (extension-name e) (builtin-extension-names)))) (loaded-extensions)))
(define (names) (map extension-name (user-extensions)))
(define (key-kind seq)
  (let-values ([(kind name) (lookup-key (list global-keymap) (parse-key-sequence seq))]) kind))

;; A built-in-style command that extensions will override.
(define-command (lt-base) #:title "Base" #:keys ("Ctrl-F3") (void))

(test-case "#lang rackmac needs no require, tracks metadata, and stays quiet"
  (clean!)
  (write-init! "#lang rackmac\n"
               "(extension-info #:name \"Mine\" #:version \"1.2\" #:requires-api 1 #:doc \"hello\")\n"
               "(define-command (lt-hello) #:title \"Hello\" #:keys (\"Ctrl-F8\") (message \"hi\"))\n"
               "(bind-key! \"Ctrl-F7\" 'lt-hello)\n"
               "(declare-hook! 'lt-hook '() \"a probe hook\")\n(add-hook! 'lt-hook void)\n"
               "(+ 1 2)\n"                              ; a stray module-level value
               "(displayln rackmac-api-version)\n")
  (define out (with-output-to-string (lambda () (reload!))))
  (check-equal? (names) '("init"))
  (check-not-false (find-command 'lt-hello))
  (define e (car (user-extensions)))
  (check-equal? (hash-ref (extension-meta e) 'name) "Mine")
  (check-equal? (hash-ref (extension-meta e) 'version) "1.2")
  (check-equal? (hash-ref (extension-counts e) 'command) 1)
  (check-equal? (hash-ref (extension-counts e) 'key) 2)
  (check-equal? (hash-ref (extension-counts e) 'hook) 1)
  (check-equal? out "1\n" "the stray (+ 1 2) is not printed; only the explicit displayln is"))

(test-case "reload replaces instead of duplicating; removing the file unloads everything"
  (clean!)
  (write-init! "#lang rackmac\n"
               "(define-command (lt-once) #:keys (\"Ctrl-F6 Ctrl-F6\") (void))\n"
               "(declare-hook! 'lt-fire '() \"a probe hook\")\n"
               "(add-hook! 'lt-fire (lambda () (message \"fired\")))\n")
  (reload!) (reload!) (reload!)
  (define before (length (regexp-match* #rx"fired" (buffer-string (messages-buffer)))))
  (run-hook 'lt-fire)
  (check-equal? (- (length (regexp-match* #rx"fired" (buffer-string (messages-buffer)))) before) 1
                "the hook fires once after three reloads")
  (check-equal? (key-kind "Ctrl-F6") 'prefix)
  (clean!) (reload!)
  (check-false (find-command 'lt-once) "command removed")
  (check-equal? (key-kind "Ctrl-F6 Ctrl-F6") 'none "chord removed")
  (check-equal? (key-kind "Ctrl-F6") 'none "emptied prefix is not left behind")
  (let ([n (length (regexp-match* #rx"fired" (buffer-string (messages-buffer))))])
    (run-hook 'lt-fire)
    (check-equal? (length (regexp-match* #rx"fired" (buffer-string (messages-buffer)))) n "hook removed")))

(test-case "overriding a command is undone on unload, restoring the original"
  (clean!)
  (write-init! "#lang rackmac\n"
               "(define-command (lt-base) #:title \"Override\" #:keys (\"Ctrl-F3\" \"Ctrl-F4\") (void))\n")
  (reload!)
  (check-equal? (command-title (find-command 'lt-base)) "Override")
  (check-equal? (key-kind "Ctrl-F4") 'command)
  (clean!) (reload!)
  (check-equal? (command-title (find-command 'lt-base)) "Base")
  (check-equal? (key-kind "Ctrl-F3") 'command "original binding survives")
  (check-equal? (key-kind "Ctrl-F4") 'none))

(test-case "an API version that is too new is a compile-time error and registers nothing"
  (clean!)
  (write-init! "#lang rackmac\n"
               "(define-command (lt-never) (void))\n"
               "(extension-info #:requires-api 999)\n")
  (check-regexp-match #rx"needs Rackmac API 999" (reload!))
  (check-false (find-command 'lt-never))
  (check-equal? (names) '()))

(test-case "a bad key string is a compile-time error naming the string"
  (clean!)
  (write-init! "#lang rackmac\n(define-command (lt-badkey) #:keys (\"Mod-Bogus\") (void))\n")
  (check-regexp-match #rx"unrecognised key" (reload!))
  (check-false (find-command 'lt-badkey)))

(test-case "a runtime failure unloads what the file had already registered"
  (clean!)
  (write-init! "#lang rackmac\n"
               "(define-command (lt-partial) #:keys (\"Ctrl-F2\") (void))\n"
               "(error 'init \"boom\")\n")
  (check-regexp-match #rx"init failed: .*boom" (reload!))
  (check-false (find-command 'lt-partial))
  (check-equal? (key-kind "Ctrl-F2") 'none))

(test-case "a person's extension may use the stable doors, not the internal or private tiers (rule 1)"
  (clean!)
  (write-init! "#lang racket/base\n(require rackmac/api racket/list)\n(define-command (lt-ok) (void))\n")
  (check-regexp-match #rx"Loaded 1" (reload!))
  (check-not-false (find-command 'lt-ok))
  (clean!)
  (write-init! "#lang racket/base\n(require (file \"" private-app "\"))\n(define-command (lt-sneaky) (void))\n")
  (check-regexp-match #rx"may not require app.rkt: it is private" (reload!))
  (check-false (find-command 'lt-sneaky))
  (clean!)
  (write-init! "#lang racket/base\n(require rackmac/smoke)\n")
  (check-regexp-match #rx"may not require smoke.rkt: it is private" (reload!))
  (clean!)
  (write-init! "#lang rackmac\n(require rackmac/editor)\n(define-command (lt-internal) (void))\n")
  (check-regexp-match #rx"third-party extension may not require rackmac/editor" (reload!) "rule 1: the rest is internal")
  (check-false (find-command 'lt-internal)))

(test-case "ext/*.rkt loads after init.rkt, in name order, each as its own extension"
  (clean!)
  (write-init! "#lang rackmac\n(extension-info #:name \"main\")\n")
  (write-ext! "b.rkt" "#lang rackmac\n(define-command (lt-b) (void))\n")
  (write-ext! "a.rkt" "#lang rackmac\n(define-command (lt-a) (void))\n")
  (write-ext! "notes.txt" "not racket")
  (check-regexp-match #rx"Loaded 3 extension files" (reload!))
  (check-equal? (names) '("init" "a" "b"))
  (write-ext! "a.rkt" "#lang rackmac\n(error 'a \"broken\")\n")
  (reload!)
  (check-equal? (names) '("init" "b") "one broken extension does not stop the rest")
  (check-not-false (find-command 'lt-b)))

(test-case "List Extensions describes what is loaded"
  (clean!)
  (write-init! "#lang rackmac\n(extension-info #:name \"Lister\" #:doc \"listed\")\n(define-command (lt-l) (void))\n")
  (reload!)
  (run-command 'list-extensions)
  (define text (buffer-string (current-buffer)))   ; a page the app wrote: an engine tab (G2)
  (check-regexp-match #rx"Lister" text)
  (check-regexp-match #rx"1 command" text)
  (check-regexp-match #rx"listed" text))

(test-case "the generated init template loads under #lang rackmac and its command works"
  (clean!)
  (run-command 'customize-with-code)                   ; writes the template and opens it
  (check-true (file-exists? (build-path dir "init.rkt")))
  (check-regexp-match #rx"^#lang rackmac" (file->string (build-path dir "init.rkt")))
  (check-regexp-match #rx"Loaded 1" (reload!))
  (check-not-false (find-command 'insert-date))
  (define b (new-buffer! "scratch-for-template"))
  (set-current-buffer! b)
  (run-command 'insert-date)
  (check-true (> (string-length (buffer-string b)) 0) "Insert Date inserted something"))

(test-case "the new metadata keywords work from #lang rackmac"
  (clean!)
  (write-init! "#lang rackmac\n"
               "(define-command (lt-meta) #:title \"Meta\" #:aliases (\"frobnicate\" \"twiddle\")\n"
               "  #:help \"Does it.\" #:icon \"play\" #:when (lambda () #t) (void))\n")
  (check-regexp-match #rx"Loaded 1" (reload!))
  (define c (find-command 'lt-meta))
  (check-equal? (command-aliases c) '("frobnicate" "twiddle"))
  (check-equal? (command-help c) "Does it.")
  (check-equal? (command-icon c) "play")
  (check-true (command-enabled? c))
  (clean!) (reload!)
  (check-false (find-command 'lt-meta) "and it unloads with the extension"))

(test-case "the API check holds when the language modules compile on demand (no .zo files)"
  ;; In an uncompiled checkout `#lang rackmac` compiles while the extension loads, and its
  ;; own require of ../version.rkt must not look like an extension reaching into the core.
  (parameterize ([use-compiled-file-paths '()])
    (clean!)
    (write-init! "#lang rackmac\n(define-command (lt-ondemand) (void))\n")
    (check-regexp-match #rx"Loaded 1" (reload!))
    (check-not-false (find-command 'lt-ondemand))
    (clean!)
    (write-init! "#lang rackmac\n(require (file \"" private-app "\"))\n")
    (check-regexp-match #rx"may not require app.rkt: it is private" (reload!))))

(test-case "the API check is not fooled by path spelling (case, .., symlink)"
  (define editor-path (build-path root "rackmac" "app.rkt"))
  (define upper (string-upcase (path->string (simplify-path editor-path))))   ; macOS: case-insensitive FS
  (define dotted (path->string (build-path root "rackmac" "lang" 'up "app.rkt")))
  (define link (build-path dir "sneaky-link.rkt"))
  (when (link-exists? link) (delete-file link))
  (make-file-or-directory-link (simplify-path editor-path) link)
  (for ([spelling (list upper dotted (path->string link))])
    (clean!)
    (write-init! "#lang racket/base\n(require (file \"" spelling "\"))\n(define lt-evil 1)\n")
    (when (or (not (equal? spelling upper)) (file-exists? upper))    ; skip the case test on case-sensitive disks
      (check-regexp-match #rx"may not require app.rkt: it is private" (reload!) spelling))))

(test-case "inside Rackmac.app the check reads raco exe's embedded names, with the same message"
  ;; In the bundle there are no files: rackmac/editor.rkt is the embedded module
  ;; '|#%embedded:rackmac/editor:| (BUNDLE's probe of a built app, 2026-12-18), and every
  ;; spelling of the requirement resolves to that name. The prefix is the bundle's, set here.
  (define prefix "#%embedded:rackmac/")
  (parameterize ([embedded-prefix prefix])
    (define (cn s) (core-name (string->symbol (string-append "#%embedded:" s ":"))))
    (check-equal? (cn "rackmac/editor") "editor.rkt")
    (check-equal? (cn "rackmac/api") "api.rkt")
    (check-equal? (cn "rackmac/lang/reader") "lang/reader.rkt")
    (check-equal? (cn "rackmac/ext/tags") "ext/tags.rkt")
    (check-equal? (cn "rackmac/text-engine/document") "text-engine/document.rkt")
    (check-false (cn "rally/rally-text/main") "another package is not the core")
    (check-false (cn "racket/list"))
    (check-equal? (core-name (list (string->symbol (string-append prefix "api:")) 'reader)) "api.rkt"
                  "a submodule has its module's name")
    (for ([private '("app" "smoke" "eval")])
      (clean!)
      (write-init! "#lang racket/base\n(require (quote |" prefix private ":|))\n(define-command (lt-embedded) (void))\n")
      (check-regexp-match (regexp (string-append "^require: extensions may not require "
                                                 (regexp-quote private) "[.]rkt: it is private"))
                          (let ([echo (reload!)]) (cadr (regexp-match #rx"failed: (.*)$" echo)))
                          private)
      (check-false (find-command 'lt-embedded)))
    (for ([allowed '("api" "lang/rackmac" "editor")])
      (clean!)
      (write-init! "#lang racket/base\n(require (quote |" prefix allowed ":|))\n")
      (check-false (regexp-match? #rx"private" (or (reload!) "")) allowed)))
  (check-false (core-name '|#%embedded:rackmac/editor:|) "a checkout has no embedded names"))

(test-case "a raising #:when is reported, and the command stays enabled"
  (define reported #f)
  (define-command (lt-bad-when) #:when (lambda () (error "when broke")) (void))
  (parameterize ([error-reporter (lambda (who e) (set! reported who))])
    (check-true (command-enabled? (find-command 'lt-bad-when))))
  (check-eq? reported 'lt-bad-when))

(test-case "Run Document works on a #lang file (the init file, for example)"
  (check-equal? (eval-string "#lang racket/base\n(displayln \"hello from a module\")\n") "hello from a module\n")
  (check-equal? (eval-string ";; comment first\n#lang racket/base\n(display 7)") "7")
  (check-equal? (eval-string "#lang racket/base\n(display 1)") "1" "runs again under a fresh name")
  (check-equal? (eval-string "(+ 40 2)") "42" "plain forms still work"))
