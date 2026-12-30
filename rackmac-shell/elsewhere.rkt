#lang racket/base
;; Reading and writing a file that takes long, away from the window's thread: for the libraries that parts read and write files with.
(require racket/contract/base "../rackmac-kernel/time.rkt")
(provide
 (contract-out
  ;; What work gives, or in words for the person why it could not. On a thread of the kernel's, which has a processor of its own (spawn-task) unless
  ;; parallel? is #f, as for work that Rally does one call at a time. Whoever calls this for a part does so in a kernels-own. It ends with whoever waits for it, unless that is killed.
  [elsewhere (->* (symbol? (-> any/c)) (#:parallel? boolean?) any/c)]
  ;; The same for making a file's bytes: what work gives, or raises. The copies of unsaved work are made while the person types, some seconds after each other, and a
  ;; long document's takes half a second. On an ordinary thread that took turns from the letters that were typed meanwhile.
  [written-elsewhere (-> symbol? (-> any/c) any/c)]))

(define (elsewhere name work #:parallel? [parallel? #t])
  (made-by-task name parallel? "The file could not be read."
                (lambda ()
                  (with-handlers ([exn:fail:user? exn-message]
                                  [exn:fail? (lambda (e) (log-warning "rackmac: ~a: ~a" name (exn-message e)) "This file cannot be shown. It is damaged.")])
                    (work)))))

(struct raised (why))
(define (written-elsewhere name work)
  (define made (made-by-task name #t (raised (exn:fail:user "The file was not written, because this was stopped." (current-continuation-marks)))
                             (lambda () (with-handlers ([exn:fail? raised]) (work)))))
  (if (raised? made) (raise (raised-why made)) made))

;; cut-off: what it gives when the task was ended before work was done
(define (made-by-task name parallel? cut-off work)
  (define result (box cut-off))
  (define t (spawn-task #:name name #:parallel? parallel? (lambda (_w) (set-box! result (work)))))
  (dynamic-wind void (lambda () (sync (task-done-evt t))) (lambda () (task-cancel! t)))
  (unbox result))
