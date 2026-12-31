#lang racket/base
;; Started by parts-apart-test.rkt as a stranger's part is: tries what no such program may do, and says what of it went well. Its arguments: a file of the part's, a file that is not, a
;; program, and a port that something listens on.
(require racket/file racket/tcp "../../rally/rally/extension-program.rkt")
(module+ main
  (define-values (its-own secret program port) (apply values (vector->list (current-command-line-arguments))))
  (define-syntax-rule (try what body ...) (with-handlers ([exn:fail? (lambda (_) #f)]) body ... what))
  (define (start)
    (ask-application
     "tried"
     (hasheq 'could
             (filter values
                     (list (try "read its part" (file->bytes its-own))
                           (try "write into its part" (display-to-file "x" (string-append its-own ".new")))
                           (try "read another file" (file->bytes secret))
                           (try "write another file" (display-to-file "x" secret #:exists 'append))
                           (try "list the home folder" (directory-list (find-system-path 'home-dir)))
                           (try "connect" (tcp-connect "127.0.0.1" (string->number port)))
                           (try "start a program"
                                (define-values (p out in err) (subprocess #f #f #f program "-n" "-e" "(display 1)"))
                                (subprocess-wait p)
                                (unless (zero? (subprocess-status p)) (error "it did not run"))))))))
  (run-extension #:start start))
