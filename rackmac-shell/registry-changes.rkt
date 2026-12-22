#lang racket/base
;; A signal that changes when an entry is added to the registry or taken away, for what the window computes from it.
(require racket/contract/base (only-in "../rally/main.rkt" signal signal? signal-post!) "../rackmac-kernel/main.rkt")
(provide (contract-out [registry-signal (-> signal?)]))

(define changes #f)
(define (registry-signal)
  (unless changes
    (define generation (registry-generation (current-registry)))
    (define new (signal generation))
    (set! changes new)
    (void (thread (lambda ()
                    (let loop ([seen generation])
                      (define now (registry-generation (sync (registry-evt seen))))
                      (signal-post! new now)
                      (loop now))))))
  changes)
