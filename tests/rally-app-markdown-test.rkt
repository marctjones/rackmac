#lang racket/base
;; A Markdown file opened through the app on Rally's own path (open-rally-app), on Rally's headless
;; host: the built-ins it loads (Base and Markdown) load, the file opens in the Markdown Language, Return
;; continues a list, and the check dump names checked commands. On the Mac the PoC once opened a .md as
;; plain text with an empty "checked:" line because both built-ins had failed to load
;; (tests/ext-loader-phase-test.rkt has the cause).
(require "headless-host.rkt")   ; first: the host is chosen when rally/host/window.rkt is instantiated
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/string racket/runtime-path)

;; By dynamic-require, as tests/rally-app-test.rkt does: the app loads the built-ins through the loader
;; (rule 6), and the host must be headless before Rally's window module loads.
(define-runtime-path app-module "../rackmac/rally-app.rkt")
(define-runtime-path host-module "../rally/host/window.rkt")
(define-runtime-path root-module "../rally/root.rkt")
(define-runtime-path eval-module "../rackmac/eval.rkt")
(define-runtime-path editor-module "../rackmac/editor.rkt")
(define (app name) (dynamic-require app-module name))
(define (host name) (dynamic-require host-module name))

(define dir (make-temporary-file "rally-app-md~a" 'directory))
(define file (build-path dir "list.md"))
(display-to-file "- one" file)
(define dump-file (build-path dir "dump.txt"))
(void (putenv "RACKMAC_CHECK_DUMP" (path->string dump-file)))

(define win ((app 'open-rally-app) file))
(define (step!) ((host 'run-host-step!) #:timeout 0) ((host 'window-run-frame!) win))
(define (key! k) ((dynamic-require root-module 'root-key!) ((host 'window-root) win) 'key-down k) (step!))
(define (buffer) ((dynamic-require editor-module 'current-buffer)))
(define (dump) (file->string dump-file))

(test-case "Base and Markdown load"
  (check-equal? ((dynamic-require eval-module 'failed-builtin-extensions)) '()))

(test-case "a .md file opens in the Markdown Language"
  (step!)
  (check-equal? (send (buffer) get-mode) 'markdown-mode))

(test-case "Return at the end of a list item continues the list"
  (key! 'end)
  (key! 'enter)
  (key! #\t) (key! #\w) (key! #\o)
  (check-true (string-contains? (dump) "- one\n- two")))

(test-case "the check dump names the checked commands"
  (define checked (string-trim (substring (car (string-split (dump) "\n")) (string-length "checked:"))))
  (check-not-equal? checked ""))

(test-case "nothing here loads racket/gui"
  (check-false (module-declared? 'racket/gui/base #f)))
