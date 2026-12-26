#lang racket/base
;; What a leaf's words are is worked out when it is asked for, by whichever thread asks: two at once, and one that is stopped in the middle, do no harm.
(require rackunit "../ast.rkt" "../inlines.rkt")

(test-case "two threads ask for the same words at once"
  (define begun (make-semaphore))
  (define go-on (make-semaphore))
  (define cell (make-inline-cell "" '() (lambda () (semaphore-post begun) (semaphore-wait go-on) '())))
  (define answers (make-channel))
  (define (ask!) (thread (lambda () (channel-put answers (with-handlers ([exn:fail? values]) (cell-inlines cell))))))
  (ask!) (ask!)
  (semaphore-wait begun) (semaphore-wait begun)
  (semaphore-post go-on) (semaphore-post go-on)
  (check-equal? (list (channel-get answers) (channel-get answers)) '(() ())))

(test-case "a thread that is stopped while it works them out leaves them to the next"
  (define begun (make-semaphore))
  (define wait? #t)
  (define cell (make-inline-cell "" '() (lambda () (when wait? (semaphore-post begun) (sync never-evt)) '())))
  (define first-one (thread (lambda () (cell-inlines cell))))
  (semaphore-wait begun)
  (kill-thread first-one)
  (set! wait? #f)
  (check-false (known? (inline-cell-relative cell)))
  (check-equal? (cell-inlines cell) '()))
