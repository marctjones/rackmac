#lang racket/base
;; Rackmac's shell (docs/ARCHITECTURE.md §8):
;;
;;   racket rackmac-shell/main.rkt [--safe] [file ...]
;;
;; With --safe only Rackmac's own parts are loaded, and none that the person approved or chose (launch.rkt).
;; Racket runs this before it reads the rest, which then loads sooner (rally/startup, #1079)
(module configure-runtime racket/base
  (require (only-in "../rally/rally/startup.rkt")))
(module+ main
  (require (only-in racket/list partition)
           (only-in "../rally/rally/main.rkt" run-application)
           (only-in "../rally/rally/documents.rkt" offer-recovery!)
           "approvals.rkt" "files.rkt" "launch.rkt" "note-reminders.rkt" "apart/stand-in.rkt" "pictures-apart.rkt" "recovery.rkt" "session.rkt" "settings-window.rkt" "window.rkt"
           (only-in "host.rkt") (only-in "copied.rkt") (only-in "assistant.rkt") (only-in "claude-code.rkt") (only-in "code-names.rkt") (only-in "code-run.rkt") (only-in "console-window.rkt") (only-in "compare-window.rkt") (only-in "line-note.rkt") (only-in "own-command.rkt") (only-in "part-checks.rkt") (only-in "own-definitions.rkt") (only-in "live-change.rkt") (only-in "follow-command.rkt") (only-in "parts-window.rkt") (only-in "printing.rkt") (only-in "rename-several.rkt") (only-in "shortcuts.rkt") (only-in "key-hints.rkt") (only-in "what-does-this.rkt") (only-in "command-group.rkt"))   ; which register what they add
  (define-values (flags paths-given)
    (partition (lambda (a) (equal? a "--safe")) (vector->list (current-command-line-arguments))))
  (define started? #f)
  (define (recover! recovery) (restore-place! (recover-file! recovery)))
  (define (open paths)
    (define first? (not started?))
    (set! started? #t)
    (when first? (run-strangers-apart!))      ; before the first part is loaded
    (define questions (if first? (start! #:safe? (pair? flags)) '()))
    (when first? (take-pictures-apart!))
    (define shell (open-shell!))
    (when first?
      (started! shell)
      (start-reminders!)
      (offer-recovery! application-name recover!))
    (for-each open-file! paths)
    (ask-about-parts! questions #:owner shell))
  (void (run-application open #:id "cl.skpt.rackmac" #:name application-name #:settings (settings-action open-shell!)
                         #:files paths-given))
  (ended!))
