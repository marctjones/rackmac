#lang racket/base
(void (putenv "RALLY_HOST" "headless"))
(require (only-in rally window-close!) (only-in rally/test find-all click! find run-host-step!))
(define f (vector-ref (current-command-line-arguments) 0))
(define w ((dynamic-require (path->complete-path (string->path f)) 'open-main-window)))
(define (texts) (map (lambda (h) (format "~a" h)) (find-all w #:role 'label)))
(printf "opened ~a\n" (texts))
(for ([b (find-all w #:role 'button #:name "x")]) (click! b) (for ([_ 5]) (run-host-step!)) (printf "after ~a\n" (texts)))
