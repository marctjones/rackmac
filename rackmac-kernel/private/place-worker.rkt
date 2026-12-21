#lang racket/base
;; What runs in one of the kernel's places (pool.rkt): (list module name message) in, (list 'done value) or
;; (list 'failed why) out.
(require racket/match racket/place)
(provide main)
(define (main channel)
  (let loop ()
    (match-define (list module name message) (place-channel-get channel))
    (define answer
      (with-handlers ([exn:fail? (lambda (e) (list 'failed (exn-message e)))])
        (define v ((dynamic-require (if (bytes? module) (bytes->path module) module) name) message))
        (if (place-message-allowed? v) (list 'done v) (list 'failed "the result cannot be sent from a place"))))
    (place-channel-put channel answer)
    (loop)))
