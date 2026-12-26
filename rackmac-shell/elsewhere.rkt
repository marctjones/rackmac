#lang racket/base
;; Reading a file that takes long, away from the window's thread: for the libraries that parts read files with.
(require racket/contract/base "../rackmac-kernel/time.rkt")
(provide
 (contract-out
  ;; What work gives, or in words for the person why it could not. On a thread of the kernel's, which has a processor of its own (spawn-task) unless
  ;; parallel? is #f, as for work that Rally does one call at a time. Whoever calls this for a part does so in a kernels-own. It ends with whoever waits for it, unless that is killed.
  [elsewhere (->* (symbol? (-> any/c)) (#:parallel? boolean?) any/c)]))

(define (elsewhere name work #:parallel? [parallel? #t])
  (define result (box "The file could not be read."))
  (define t
    (spawn-task #:name name #:parallel? parallel?
                (lambda (_w)
                  (set-box! result
                            (with-handlers ([exn:fail:user? exn-message]
                                            [exn:fail? (lambda (e) (log-warning "rackmac: ~a: ~a" name (exn-message e)) "This file cannot be shown. It is damaged.")])
                              (work))))))
  (dynamic-wind void (lambda () (sync (task-done-evt t))) (lambda () (task-cancel! t)))
  (unbox result))
