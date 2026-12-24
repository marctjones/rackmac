#lang racket/base
;; Rackmac's new shell, the second entry point beside the old core (docs/ARCHITECTURE.md §8):
;;
;;   racket rackmac-shell/main.rkt [file ...]
(module+ main
  (require (only-in "../rally/main.rkt" document-set-ids keep-settings! offer-recovery! run-application signal-peek)
           (only-in "../rackmac-kernel/main.rkt" start-kernel!)
           "files.rkt" "recovery.rkt" "session.rkt" "settings.rkt" "settings-window.rkt" "window.rkt"
           (only-in "host.rkt") (only-in "kinds/markdown.rkt"))   ; which register what they add
  (define started? #f)
  (define (recover! recovery) (restore-place! (recover-file! recovery)))
  (define (open paths)
    (define first? (not started?))
    (set! started? #t)
    (when first? (restore-session!))
    (open-shell!)
    (when first? (offer-recovery! application-name recover!))
    (cond [(pair? paths) (for-each open-file! paths)]
          [(null? (signal-peek (document-set-ids files))) (new-file!)]))
  (keep-settings! application-name)
  (start-kernel!)
  (load-settings!)
  (discard-old-copies!)
  (void (run-application open #:id "cl.skpt.rackmac" #:name application-name #:settings (settings-action open-shell!)
                         #:files (vector->list (current-command-line-arguments)))))
