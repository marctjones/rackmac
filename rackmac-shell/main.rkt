#lang racket/base
;; Rackmac's new shell, the second entry point beside the old core (docs/ARCHITECTURE.md §8):
;;
;;   racket rackmac-shell/main.rkt [--safe] [file ...]
;;
;; With --safe only Rackmac's own parts are loaded, and none that the person approved or chose (docs/REDESIGN.md §3.7).
(module+ main
  (require (only-in racket/list partition)
           (only-in "../rally/main.rkt" document-set-ids keep-settings! offer-recovery! run-application signal-peek)
           (only-in "../rally/rally-platform/rally/platform/paths.rkt" app-dirs-cache app-dirs-config app-dirs-data app-paths)
           "approvals.rkt" "files.rkt" "recovery.rkt" "session.rkt" "settings.rkt" "settings-window.rkt" "start.rkt" "stop.rkt" "window.rkt"
           (only-in "host.rkt") (only-in "kinds/markdown.rkt"))   ; which register what they add
  (define-values (flags paths-given)
    (partition (lambda (a) (equal? a "--safe")) (vector->list (current-command-line-arguments))))
  ;; On the interface thread, as everything that sets a signal: the first change to a document or to the registry is posted to
  ;; that thread, which begins with it. Gives what is to be asked about the person's parts.
  (define (start!)
    (define folders (app-paths application-name))
    (keep-settings! application-name)
    (define questions
      (start-parts! #:file (build-path (app-dirs-config folders) "kernel.rktd") #:kept-in (build-path (app-dirs-cache folders) "parts")
                    #:person (parts-in (build-path (app-dirs-config folders) "parts"))
                    #:never (list (app-dirs-config folders) (app-dirs-data folders)) #:safe? (pair? flags)))
    (load-settings!)
    (discard-old-copies!)
    (restore-session!)
    questions)
  (define started? #f)
  (define (recover! recovery) (restore-place! (recover-file! recovery)))
  (define (open paths)
    (define first? (not started?))
    (set! started? #t)
    (define questions (if first? (start!) '()))
    (open-shell!)
    (when first? (offer-recovery! application-name recover!))
    (cond [(pair? paths) (for-each open-file! paths)]
          [(null? (signal-peek (document-set-ids files))) (new-file!)])
    (ask-about-parts! questions #:owner (open-shell!)))
  (void (run-application open #:id "cl.skpt.rackmac" #:name application-name #:settings (settings-action open-shell!)
                         #:files paths-given))
  (start-again-if-asked!))
