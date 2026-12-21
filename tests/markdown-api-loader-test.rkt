#lang racket/base
;; Markdown's door through the loader (split from tests/markdown-api-test.rkt at Markdown's move): an extension
;; requires rackmac/ext/markdown/api and gets the loaded Markdown's instance (a `document?` that accepts the app's
;; parse, the note the Language parsed); a private core module is still refused; rackmac-markdown/ loads as the app's
;; own instance; the bundle's names.
;; Loader only (rule 6): no Markdown module is required here. load-init! loads the built-ins as the app does, Markdown
;; among them; the probes read it through the door.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string racket/runtime-path
         "../rackmac/command.rkt" "../rackmac/eval.rkt" "../rackmac/editor.rkt"
         "../rackmac/hook.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text)
         (only-in (submod "../rackmac/eval.rkt" for-tests) embedded-prefix core-name library-of)
         (only-in "../rackmac-markdown/main.rkt" parse-document all-extensions document-blocks)
         (only-in "../rackmac-markdown/ast.rkt" document? heading?))

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

;; the door's require form, built with format: migration-test's rule-6 grep reads a require form naming an extension
;; anywhere in this file, inside a string too, as a static require of it
(define door-require (format "(~a rackmac/ext/markdown/api)" 'require))

(define note "---\nmatter: Roe v. Doe\n---\n# TODO File the motion\n\nSee [the brief](docs/brief.md) and [[Other Note]].\n\n- [ ] draft\n- [x] sent\n")
(define doc (parse-document note #:extensions all-extensions))

(define dir (make-temporary-file "rackmac-mdapi~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define (write! path . lines) (make-parent-directory* path) (display-to-file (string-append* lines) path #:exists 'truncate))
(define (write-init! . lines) (apply write! (build-path dir "init.rkt") lines))
(define (clean!)
  (when (file-exists? (build-path dir "init.rkt")) (delete-file (build-path dir "init.rkt")))
  (when (directory-exists? (build-path dir "ext")) (delete-directory/files (build-path dir "ext"))))
(define last-echo #f)
(add-hook! 'echo (lambda (s) (set! last-echo s)))
(define (reload!) (set! last-echo #f) (load-init!) last-echo)
(define f (open-test-window!))

(test-case "an extension requires rackmac/ext/markdown/api, and its document? accepts the document the app parsed"
  (clean!)
  (write-init! "#lang rackmac\n" door-require "\n"
               "(define-command (mda-probe) #:title \"Probe\"\n"
               "  (define b (current-buffer))\n"
               "  (define d (current-md-document b))\n"
               "  (message \"probe doc=~a blocks=~a matter=~a task-edits=~a\" (document? d) (length (document-blocks d))\n"
               "           (front-matter-field (buffer-string b) \"matter\")\n"
               "           (length (toggle-task-edits d (string-length (buffer-string b))))))\n")
  (check-regexp-match #rx"Loaded 1" (reload!))
  (define b (new-buffer! "probe.md" #:mode 'markdown-mode))
  (insert-text note b)
  (set-current-buffer! b)
  (run-command 'mda-probe)
  (check-regexp-match #rx"probe doc=#t blocks=[0-9]+ matter=Roe v. Doe" (buffer-string (messages-buffer))
                      "the extension's `document?` is the app's, so it accepts the app's own parse")
  (clean!) (void (reload!)))

(test-case "the same instance: an extension's door reads the loaded Markdown's md-doc and the app's library"
  ;; Through a real extension load: rule 4 takes another extension's api.rkt from the loaded extension, so the
  ;; probe's current-md-document reads the document the loaded Language parsed (a second md-doc would have none),
  ;; and its document? and heading? are rackmac-markdown's own (the app's instance, rules 1 and 2).
  (clean!)
  (write-init! "#lang rackmac\n" door-require "\n"
               "(declare-hook! 'mda-same '(k) \"the test calls k with the door's bindings\")\n"
               "(add-hook! 'mda-same (lambda (k) (k current-md-document document? heading?)))\n")
  (void (reload!))
  (define got #f)
  (run-hook 'mda-same (lambda vs (set! got vs)))
  (check-not-false got "the extension loaded and added its hook")
  (when got
    (define b (new-buffer! "same.md" #:mode 'markdown-mode))
    (insert-text note b)
    (set-current-buffer! b)
    ;; (first got) is the door's contracted export: a contract wraps it per requiring module, so not eq?-comparable
    (check-true (document? ((first got) b)) "the door's md-doc is the loaded Markdown's: it has the note's parse")
    (check-eq? (second got) document?)
    (check-true ((third got) (cadr (document-blocks doc))) "the extension's `heading?` accepts the app's parse"))
  (clean!) (void (reload!)))

(define private-app (path->string (build-path root "rackmac" "app.rkt")))
(define library-main (path->string (build-path root "rackmac-markdown" "main.rkt")))
(define library-ast (path->string (build-path root "rackmac-markdown" "ast.rkt")))

(test-case "only the private list is refused"
  (clean!)
  (write-init! "#lang racket/base\n(require (file \"" private-app "\"))\n")
  (check-regexp-match #rx"may not require app.rkt: it is private" (reload!))
  (clean!) (void (reload!)))

(test-case "rackmac-markdown/ is internal (rule 1's tiers, A6): refused to a person's extension, a built-in's instance is the app's"
  (for ([lib (list library-main library-ast)])
    (clean!)
    (write-init! "#lang rackmac\n(require (file \"" lib "\"))\n(define-command (mda-lib) (void))\n")
    (check-regexp-match #rx"third-party extension may not require rackmac-markdown" (or (reload!) "") lib)
    (check-false (find-command 'mda-lib)))
  (clean!)
  (define dir (make-temporary-directory "rackmac-mda~a"))
  (define inside (build-path dir "inside.rkt"))
  (display-to-file (string-append "#lang racket/base\n(require (file \"" library-ast "\"))\n(provide v)\n(define v document?)\n")
                   inside)
  (define e (load-extension! inside #:builtin? #t))
  (check-eq? (extension-ref e 'v) (dynamic-require (string->path library-ast) 'document?)
             "a built-in's rackmac-markdown/ast is the app's instance (rule 2)")
  (unload-extension/dependents! e)
  (delete-directory/files dir)
  (clean!)
  (write-init! "#lang rackmac\n" door-require "\n(define-command (mda-ok) (void))\n")
  (check-regexp-match #rx"Loaded 1" (reload!) "the door itself loads, though it requires the library")
  (check-not-false (find-command 'mda-ok))
  (clean!) (void (reload!)))

(test-case "the bundle's names: the library is a library, the door an extension's module (checked in a checkout)"
  ;; In Rackmac.app there are no files; raco exe names modules by collection path (BUNDLE's probe of a built app
  ;; for rackmac/…; the name of the library's modules is the same convention and is NOT observed: MD-1's bundle smoke run).
  (define prefix "#%embedded:rackmac/")
  (parameterize ([embedded-prefix prefix])
    (define (sym s) (string->symbol (string-append "#%embedded:" s ":")))
    (check-equal? (core-name (sym "rackmac/ext/markdown/api")) "ext/markdown/api.rkt")
    (check-equal? (library-of (sym "rackmac-markdown/main")) "rackmac-markdown")
    (check-equal? (library-of (sym "rackmac-markdown/ast")) "rackmac-markdown")
    (check-false (library-of (sym "rackmac/ext/markdown/api")) "the door is not a library")
    (check-false (library-of (sym "rackmac/editor")))
    (check-equal? (library-of (sym "rackmac-text/main")) "rackmac-text" "TEXT-API's library is refused the same way")
    (check-false (core-name (sym "rackmac-markdown/main")) "the library is not core: its own rule applies")
    (clean!)
    (write-init! "#lang racket/base\n(require (quote |#%embedded:rackmac-markdown/main:|))\n(define-command (mda-embedded) (void))\n")
    (check-regexp-match #rx"third-party extension may not require rackmac-markdown" (or (reload!) "")
                        "a sibling library is internal by its bundle name too (rule 1's tiers)")
    (clean!)
    (write-init! "#lang racket/base\n" (format "(~a (quote |#%embedded:rackmac/ext/markdown/api:|))" 'require) "\n")
    (check-false (regexp-match? #rx"may not require" (or (reload!) ""))
                 "the door's embedded name passes"))
  (check-false (library-of '|#%embedded:rackmac-markdown/main:|) "a checkout has no embedded names")
  (clean!) (void (reload!)))

