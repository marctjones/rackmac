#lang racket/base
;; Rackmac's new shell, the second entry point beside the old core (docs/ARCHITECTURE.md §8):
;;
;;   racket rackmac-shell/main.rkt [--safe] [file ...]
;;
;; With --safe only Rackmac's own parts are loaded, and none that the person approved or chose (launch.rkt).
(module+ main
  (require (only-in racket/list partition)
           (only-in "../rally/rally/main.rkt" document-set-ids offer-recovery! run-application signal-peek)
           "approvals.rkt" "files.rkt" "launch.rkt" "recovery.rkt" "session.rkt" "settings-window.rkt" "window.rkt"
           (only-in "host.rkt") (only-in "kinds/markdown.rkt") (only-in "own-command.rkt") (only-in "parts-window.rkt"))   ; which register what they add
  (define-values (flags paths-given)
    (partition (lambda (a) (equal? a "--safe")) (vector->list (current-command-line-arguments))))
  (define started? #f)
  (define (recover! recovery) (restore-place! (recover-file! recovery)))
  (define (open paths)
    (define first? (not started?))
    (set! started? #t)
    (define questions (if first? (start! #:safe? (pair? flags)) '()))
    (define shell (open-shell!))
    (when first?
      (started! shell)
      (offer-recovery! application-name recover!))
    (cond [(pair? paths) (for-each open-file! paths)]
          [(null? (signal-peek (document-set-ids files))) (new-file!)])
    (ask-about-parts! questions #:owner shell))
  (void (run-application open #:id "cl.skpt.rackmac" #:name application-name #:settings (settings-action open-shell!)
                         #:files paths-given))
  (ended!))
