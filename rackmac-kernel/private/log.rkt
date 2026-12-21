#lang racket/base
;; The kernel's own logger, for what cannot reach the reporter service: a problem in a module below the registry, or a
;; failure of the reporter itself. `racket -W warning@rackmac-kernel` shows it.
(provide kernel-logger log-kernel-problem)
(define kernel-logger (make-logger 'rackmac-kernel (current-logger)))
(define (log-kernel-problem fmt . args)
  (log-message kernel-logger 'warning 'rackmac-kernel (apply format fmt args) #f))
