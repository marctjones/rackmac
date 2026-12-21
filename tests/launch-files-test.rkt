#lang racket/base
;; The person's shortcuts.rkt and toolbar.rkt load on the launch point launch-before-extensions (not by a direct call
;; in app.rkt), and before init.rkt: its bind-key! on the same shortcut wins.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/file racket/runtime-path
         "../rackmac/app.rkt" "../rackmac/keymap.rkt" "../rackmac/platform.rkt"
         "../rackmac/ext/base/shortcuts-file.rkt" "../rackmac/ext/base/toolbar-file.rkt" "../rackmac/toolbar.rkt"
         "../rackmac/hook.rkt" (prefix-in api: "../rackmac/api.rkt"))

(define-runtime-path root "..")
(current-library-collection-paths (cons (simplify-path root) (current-library-collection-paths)))

(define (bound s)
  (define-values (kind cmd) (lookup-key (list global-keymap) (parse-key-sequence s)))
  (and (eq? kind 'command) cmd))

(make-directory* (config-dir))
(display-to-file "#lang rackmac/keymap\n(\"Mod-Shift-F7\" insert-date)\n(\"Mod-Shift-F8\" insert-date)\n"
                 (shortcuts-file-path) #:exists 'replace)
(display-to-file "#lang rackmac/toolbar\n(insert-date add)\n" (toolbar-file-path) #:exists 'replace)
(display-to-file "#lang rackmac\n(bind-key! \"Mod-Shift-F8\" 'undo)\n" (build-path (config-dir) "init.rkt") #:exists 'replace)

(test-case "launch-documents! without launch points leaves the files alone"
  (define f (open-test-window!))
  (launch-documents! '())
  (check-false (bound "Mod-Shift-F7")))

(test-case "launch-documents! with launch points binds the shortcuts file, and init.rkt's bind-key! still wins"
  (launch-documents! '() #:launch-points? #t)
  (check-equal? (bound "Mod-Shift-F7") 'insert-date "a shortcut from the file binds")
  (check-equal? (bound "Mod-Shift-F8") 'undo "init.rkt's bind-key! wins over the file")
  (check-true (and (assoc 'insert-date (toolbar-layout-added)) #t) "the toolbar file's button is added"))
