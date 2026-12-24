#lang racket/base
;; Rackmac's new shell, the second entry point beside the old core (docs/ARCHITECTURE.md §8):
;;
;;   racket rackmac-shell/main.rkt [file ...]
(module+ main
  (require racket/runtime-path
           (only-in "../rally/main.rkt" document-set-ids keep-settings! offer-recovery! run-application signal-peek)
           (only-in "../rally/rally-platform/rally/platform/paths.rkt" app-dirs-cache app-dirs-config app-dirs-data app-paths)
           (only-in "../rackmac-kernel/main.rkt" load-parts! recent-reports report-message set-kernel-home! start-kernel!)
           "files.rkt" "recovery.rkt" "session.rkt" "settings.rkt" "settings-window.rkt" "window.rkt"
           (only-in "host.rkt") (only-in "kinds/markdown.rkt"))   ; which register what they add
  (define-runtime-path shipped "../rackmac-parts")
  ;; On the interface thread, as everything that sets a signal: the first change to a document or to the registry is posted to
  ;; that thread, which begins with it.
  (define (start!)
    (define folders (app-paths application-name))
    (keep-settings! application-name)
    (set-kernel-home! #:file (build-path (app-dirs-config folders) "kernel.rktd") #:shipped shipped
                      #:kept-in (build-path (app-dirs-cache folders) "parts")
                      #:never (list (app-dirs-config folders) (app-dirs-data folders)))
    ;; Documents first: the others ask it as they start. Shipped parts are asked nothing about.
    (define names '("documents" "history" "settings" "text"))
    (define-values (parts _questions) (load-parts! (for/list ([name (in-list names)]) (build-path shipped name))))
    ;; Without them there is nothing to edit or to save, and no window to say so in.
    (unless (= (length parts) (length names))
      (error 'rackmac "its own parts did not load: ~a" (map report-message (recent-reports (length names)))))
    (start-kernel!)
    (load-settings!)
    (discard-old-copies!)
    (restore-session!))
  (define started? #f)
  (define (recover! recovery) (restore-place! (recover-file! recovery)))
  (define (open paths)
    (define first? (not started?))
    (set! started? #t)
    (when first? (start!))
    (open-shell!)
    (when first? (offer-recovery! application-name recover!))
    (cond [(pair? paths) (for-each open-file! paths)]
          [(null? (signal-peek (document-set-ids files))) (new-file!)]))
  (void (run-application open #:id "cl.skpt.rackmac" #:name application-name #:settings (settings-action open-shell!)
                         #:files (vector->list (current-command-line-arguments)))))
