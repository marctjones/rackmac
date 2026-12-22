#lang racket/base
;; Rackmac's new shell, the second entry point beside the old core (docs/ARCHITECTURE.md §8):
;;
;;   racket rackmac-shell/main.rkt [file ...]
(module+ main
  (require (only-in "../rally/main.rkt" keep-settings! offer-recovery! run-application)
           (only-in "../rackmac-kernel/main.rkt" start-kernel!)
           "files.rkt" "window.rkt" (only-in "kinds/markdown.rkt"))   ; which registers its kind
  (define started? #f)
  (define (open paths)
    (open-shell!)
    (unless started?
      (set! started? #t)
      (offer-recovery! application-name (lambda (r) (show-view! (recover-file! r)))))
    (cond [(pair? paths) (for ([path (in-list paths)]) (show-view! (open-file! path)))]
          [(null? (open-files)) (show-view! (new-file!))]))
  (keep-settings! application-name)
  (start-kernel!)
  (void (run-application open #:id "cl.skpt.rackmac" #:name application-name
                         #:files (vector->list (current-command-line-arguments)))))
