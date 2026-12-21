#lang racket/base
;; Application startup, on Rally: the built-in extensions, the launch points, the window (rally-app.rkt),
;; the person's init.rkt and ext/, and the files named on the command line. Nothing here or below reaches
;; racket/gui (tests/gui-free-test.rkt).
;;
;;   racket main.rkt [file ...]            from a checkout (RALLY_HOST picks the host: cocoa on macOS,
;;   racket -l- rackmac/app [file ...]     gtk on Linux, headless in tests)
(require "no-front.rkt"                  ; first: RACKMAC_NO_FRONT must act before Rally's host loads
         racket/contract/base
         "rally-app.rkt"                 ; the window shell; its first require installs the Rally host's services
         "editor.rkt" "eval.rkt" "hook.rkt" (only-in "host.rkt" call-after)
         (only-in "builtin-extensions.rkt" builtin-compile-deps)
         "saving.rkt"                    ; Save, Close and Quit
         "recovery.rkt"                  ; crash recovery's offer, first on launch-documents-opened
         "stop.rkt"                      ; a stopped command's document goes back as it was (A3, #615)
         "ui/settings-dialog.rkt"        ; File > Settings…
         (only-in "panel.rkt" document-text-reader)
         (only-in "text-first.rkt" text-first-read)
         "ui/appearance-menu.rkt"        ; View > Editor Theme
         ;; feature modules: one per line, so parallel work doesn't collide here
         "lang-plain-text.rkt"           ; plain text in the text engine
         "show-definition.rkt"           ; right-click > Show Definition opens where a thing was defined
         "smoke.rkt")                    ; #286: RACKMAC_SMOKE=1 checks startup and exits
;; A described document view reads its file as text first: an open tab's text, else the file (text-first.rkt).
(document-text-reader text-first-read)

;; Never instantiated: makes `raco make main.rkt` compile every built-in (the loader loads them dynamically).
(builtin-compile-deps)

(provide (contract-out
          [main (-> (listof path-string?) any)]
          [launch-documents! (->* ((listof path-string?)) (#:launch-points? boolean?) any)]))

;; Built-ins first: their launch functions and the Languages their files open in. Then the launch points,
;; the window on the first file, the person's customizations and the other files (launch-documents!).
(define (main args)
  ;; Word, Docling and Publishing wait (#618): they load when one of their files opens, or once the window is up.
  (defer-builtins!)
  (load-app-extensions!)              ; and the launch-enable point
  (define win (open-rally-app (and (pair? args) (car args))))
  (launch-documents! (if (pair? args) (cdr args) '()) #:launch-points? #t)
  (when (smoke-requested?)
    (load-deferred-builtins!)        ; smoke checks every built-in's commands
    (exit (if (run-smoke! win args) 0 1)))
  (void (call-after 0 load-deferred-builtins!))   ; after the first frame
  (run-rally-app!))

;; The person's customizations, then the documents (#:launch-points? #t from main only: tests run no launch point,
;; so no timer, watcher or spell checker starts in a test). Extensions load first, so a file whose Language an
;; extension defines opens in it when named at launch, recovered or restored from the last session.
(define (launch-documents! args #:launch-points? [launch-points? #f])
  (when launch-points? (run-launch-point! 'launch-before-extensions))
  (load-init!)                       ; built-in extensions, init.rkt and ext/*.rkt
  (for ([a (in-list args)]) (set-current-buffer! (open-file! a)))
  ;; Crash recovery's offer (recovery.rkt, core: first on this point) and the session's restore (an extension)
  ;; are functions on it.
  (when launch-points?
    (run-launch-point! 'launch-documents-opened args)
    (set-launch-finished!)))         ; hook.rkt: the real launch is over; a reload's re-run sees it set

;; Installed launch (#285): `racket -l- rackmac/app [file ...]`. From a checkout, `racket main.rkt`.
(module+ main
  (main (vector->list (current-command-line-arguments))))
