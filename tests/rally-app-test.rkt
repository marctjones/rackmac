#lang racket/base
;; The app on Rally (rackmac/rally-app.rkt), on Rally's headless host: a Markdown file opens in the
;; engine view, keys edit it, the menu bar comes from the commands (File > Save, View > Show Markdown
;; Source), commands run from it, and the check dump says what the document holds.
(require "no-front.rkt")
(require "isolated-home.rkt")
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/file racket/list racket/string racket/runtime-path)

;; required after RALLY_HOST is set: the host is chosen when rally/host/window.rkt is instantiated
(define-runtime-path app-module "../rackmac/rally-app.rkt")
(define-runtime-path host-module "../rally/host/window.rkt")
(define-runtime-path root-module "../rally/root.rkt")
(define-runtime-path menu-module "../rally/menu-bar.rkt")
(define app (lambda (name) (dynamic-require app-module name)))
(define host (lambda (name) (dynamic-require host-module name)))
(define root-key! (dynamic-require root-module 'root-key!))
(define mb (lambda (name) (dynamic-require menu-module name)))

(define dir (make-temporary-file "rally-app~a" 'directory))
(define file (build-path dir "note.md"))
(call-with-output-file file (lambda (out) (void (write-string "# Title\n\nSome *words*.\n" out))))
(define dump-file (build-path dir "dump.txt"))
(void (putenv "RACKMAC_CHECK_DUMP" (path->string dump-file)))

(define win ((app 'open-rally-app) file))
(define (root) ((host 'window-root) win))
(define (step!) ((host 'run-host-step!) #:timeout 0) ((host 'window-run-frame!) win))
(define (dump) (file->string dump-file))

(define (menu titled)
  (for/first ([m (in-list ((mb 'menu-bar*-menus) ((app 'rally-app-menu-bar))))]
              #:when (equal? ((mb 'bar-menu*-label) m) titled))
    m))
(define (item menu-title label)
  (for/first ([i (in-list ((mb 'bar-menu*-items) (menu menu-title)))]
              #:when (and ((mb 'menu-command*?) i) (equal? ((mb 'menu-command*-label) i) label)))
    i))

;; The dump's first line names the checked commands; Markdown source is toggle-markdown-view.
(define (source-view?)
  (and (member "toggle-markdown-view" (string-split (car (string-split (dump) "\n")))) #t))

(test-case "the file opens in Markdown's formatted view"
  (step!)
  (check-false (source-view?))
  (check-true (string-contains? (dump) "# Title")))

(test-case "the menu bar comes from the commands"
  (check-not-false (item "Edit" "Undo"))
  (check-not-false (item "View" "Show Markdown Source")))

(test-case "typing edits the document"
  (root-key! (root) 'key-down #\X)
  (step!)
  (check-true (string-contains? (dump) "X")))

(test-case "a menu command runs: View > Show Markdown Source"
  (((mb 'menu-command*-action) (item "View" "Show Markdown Source")))
  (step!)
  (check-true (source-view?))
  (check-not-false (item "View" "Show Formatted") "the item's title follows its state"))

(test-case "Undo from the menu takes the typing back"
  (((mb 'menu-command*-action) (item "Edit" "Undo")))
  (step!)
  (check-false (string-contains? (dump) "X")))

(test-case "the app ran without loading racket/gui, its extensions included"
  ;; the static check (tests/gui-free-test.rkt) cannot see the loader's dynamic requires
  (check-false (module-declared? 'racket/gui/base #f)))
