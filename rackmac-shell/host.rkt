#lang racket/base
;; What the kernel's doors need of the program that has the window (rackmac-kernel/private/doors.rkt): the clipboard, opening
;; a link or a file with the system, the trash, starting a program with a limit on its memory, and flushing a file to the disk. Rally refuses to open a file that would run (#862).
(require (only-in "../rally/rally/main.rkt" call-soon request-clipboard-text)
         (only-in "../rally/rally/platform/files.rkt" open-file open-url trash!)
         (only-in "../rally/rally/platform/processes.rkt" launch-worker worker-kill! worker-memory-limited? worker-stderr worker-stdin worker-stdout worker-subprocess)
         "../rackmac-kernel/main.rkt" "flush.rkt")

;; On Windows the system ends what a program started only through a job, which Rally makes for a worker with a limit, and lets go of on a thread of the custodian that was
;; current at the start. So the worker belongs to a custodian of Rackmac's own, which outlives the caller's: when the caller's is shut down, the program is ended, Rally lets
;; go of the job, and the system ends the rest (rally #626).
(define rackmac-custodian (current-custodian))
(define no-limit (* 1024 1024))      ; megabytes: more than a computer has
(define (launch-with-its-children path arguments megabytes)
  (define callers (make-custodian-box (current-custodian) #t))
  (define own (make-custodian rackmac-custodian))
  (parameterize ([current-custodian own])
    (define w (launch-worker path arguments #:memory-limit (or megabytes no-limit)))
    (thread (lambda ()
              (sync callers)
              (worker-kill! w)
              (sync (worker-subprocess w))
              (worker-memory-limited? w)      ; comes back when the job is gone
              (custodian-shutdown-all own)))
    w))

;; Rally answers on its own thread only.
(register! 'host-door 'clipboard-text (lambda (on-text) (call-soon (lambda () (request-clipboard-text on-text)))))
(register! 'host-door 'open-url open-url)
(register! 'host-door 'open-file open-file)
(register! 'host-door 'trash trash!)
(register! 'host-door 'limited-program
           (lambda (path arguments megabytes)
             (define w (if (eq? (system-type) 'windows) (launch-with-its-children path arguments megabytes) (launch-worker path arguments #:memory-limit megabytes)))
             (values (worker-subprocess w) (worker-stdout w) (worker-stdin w) (worker-stderr w) (lambda () (worker-memory-limited? w)))))
(register! 'host-door 'flush-to-disk flush-to-disk!)
