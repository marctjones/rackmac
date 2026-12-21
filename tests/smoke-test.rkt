#lang racket/base
;; The startup smoke check (#286, rackmac/smoke.rkt) that RACKMAC_SMOKE=1 runs in place of
;; showing the window, here in-process against the real (hidden) window: every check passes
;; for a good start, and each failure is reported rather than raised. The same checks run
;; against the built Rackmac.app in tools/build-mac-app.rkt --smoke and in CI.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file racket/string racket/list racket/runtime-path
         "../rackmac/smoke.rkt" "../rackmac/eval.rkt" "../rackmac/editor.rkt"
         "../rackmac/settings.rkt" (only-in "../rackmac/owner.rkt" unload-extension! extension-name))
;; Markdown's Language registers the smoke's "markdown" check when the loader loads Markdown (below), as in the app

(define-runtime-path root "..")
;; Export's pandoc.rkt is a built-in in a namespace of its own (fast path rule 6: this file calls the loader, so it
;; requires no ext/ module), so the test points it at pandoc through RACKMAC_PANDOC, which it reads on every check.
(current-library-collection-paths (cons root (current-library-collection-paths)))

(define dir (make-temporary-file "rackmac-smoke~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
;; The built-ins first, as main loads them before the window (Library fills its sidebar and start-screen slots, and
;; owns the library-folders setting): loader only, no ext/ module is required here (rule 6).
(void (load-builtin-extensions!))
(setting-set! 'library-folders '())

;; A fake pandoc 3, so the test does not depend on the machine's.
(define fake-pandoc (build-path dir "pandoc"))
(with-output-to-file fake-pandoc (lambda () (printf "#!/bin/sh\necho 'pandoc 3.1.2'\n")))
(file-or-directory-permissions fake-pandoc #o755)

(define note (build-path dir "Note.md"))
(display-to-file "# Note\n" note)

(define f (open-test-window!))     ; hidden: show is never called
(set-current-buffer! (open-file! note))

(define (smoke)
  (define out (open-output-string))
  (putenv "RACKMAC_PANDOC" (path->string fake-pandoc))
  (define ok? (run-smoke! f (list (path->string note)) out))
  (values ok? (string-split (get-output-string out) "\n")))

(define (line-for lines name)
  (findf (lambda (l) (string-prefix? l (format "smoke: ~a " name))) lines))

(test-case "a good start passes every check and ends with ok"
  (display-to-file (string-append "#lang rackmac\n(require racket/date)\n"
                                  "(define-command (smoke-test-cmd) (message \"hi\"))\n")
                   (build-path dir "init.rkt") #:exists 'truncate)
  (make-directory* (build-path dir "ext"))
  (display-to-file "#lang racket/base\n(require rackmac/api)\n(add-hook! 'echo void)\n"
                   (build-path dir "ext" "extra.rkt") #:exists 'truncate)
  (load-init!)
  (define-values (ok? lines) (smoke))
  (check-true ok? (string-join lines "\n"))
  (check-equal? (last lines) "ok")
  (for ([name '("window" "files" "init" "extensions" "pandoc" "markdown" "getting-started" "builtins" "boundary"
                "matters" "tags" "text-tools")])                    ; the last three: the features' own checks
    (check-regexp-match #rx" ok " (or (line-for lines name) "") name))
  (check-regexp-match #rx"matters [(][1-9][0-9]* registered[)].*, tags [(][1-9]" (line-for lines "builtins"))
  (check-regexp-match #rx"a reload loaded each again" (line-for lines "builtins"))
  (check-regexp-match #rx"Show Matters ran and showed its panel" (line-for lines "matters"))
  (check-regexp-match #rx"rackmac/app is refused" (line-for lines "boundary"))
  (check-regexp-match #rx"1 command registered" (line-for lines "init"))
  (check-regexp-match #rx"version 3[.]1[.]2" (line-for lines "pandoc"))
  (check-false (send f is-shown?) "the smoke check never shows the window")
  (check-true (file-exists? (build-path dir "Getting started.md"))))

(test-case "a broken init file, a missing pandoc or an unopened file fail with a reason"
  (display-to-file "#lang rackmac\n(this is not defined)\n" (build-path dir "init.rkt") #:exists 'truncate)
  (load-init!)
  (define out (open-output-string))
  (putenv "RACKMAC_PANDOC" (path->string (build-path dir "no-pandoc-here")))
  (define ok? (run-smoke! f (list (path->string (build-path dir "never-opened.md"))) out))
  (putenv "RACKMAC_PANDOC" (path->string fake-pandoc))
  (define lines (string-split (get-output-string out) "\n"))
  (check-false ok?)
  (check-equal? (last lines) "FAIL")
  (check-regexp-match #rx"^smoke: init FAIL .*init.rkt did not load: init failed" (line-for lines "init"))
  (check-regexp-match #rx"^smoke: pandoc FAIL not found" (line-for lines "pandoc"))
  (check-regexp-match #rx"^smoke: files FAIL not open" (line-for lines "files"))
  (check-regexp-match #rx"^smoke: markdown ok" (line-for lines "markdown")))

(test-case "with the export built-in unloaded, the default smoke fails: no pandoc check is registered"
  (define export (findf (lambda (e) (equal? (extension-name e) "export")) (loaded-extensions)))
  (check-not-false export "load-init! loaded export")
  (unload-extension! export)
  (define out (open-output-string))
  (check-false (run-smoke! f (list (path->string note)) out))
  (check-regexp-match #rx"^smoke: pandoc FAIL no pandoc check registered"
                      (line-for (string-split (get-output-string out) "\n") "pandoc"))
  (load-init!))                                    ; loads it again for what follows

(test-case "RACKMAC_SMOKE turns the mode on"
  (define old (getenv "RACKMAC_SMOKE"))
  (putenv "RACKMAC_SMOKE" "1")
  (check-true (smoke-requested?))
  (if old (putenv "RACKMAC_SMOKE" old) (environment-variables-set! (current-environment-variables) #"RACKMAC_SMOKE" #f))
  (unless old (check-false (smoke-requested?))))

(environment-variables-set! (current-environment-variables) #"RACKMAC_PANDOC" #f)
