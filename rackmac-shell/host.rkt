#lang racket/base
;; What the kernel's doors need of the program that has the window (rackmac-kernel/private/doors.rkt): the clipboard, opening
;; a link or a file with the system, the trash, starting a program with a limit on its memory, and flushing a file to the disk. Rally refuses to open a file that would run (#862).
(require (only-in "../rally/rally/main.rkt" call-soon request-clipboard-text)
         (only-in "../rally/rally/platform/files.rkt" open-file open-url trash!)
         (only-in "../rally/rally/platform/processes.rkt" launch-worker worker-memory-limited? worker-stderr worker-stdin worker-stdout worker-subprocess)
         "../rackmac-kernel/main.rkt" "flush.rkt")

;; Rally answers on its own thread only.
(register! 'host-door 'clipboard-text (lambda (on-text) (call-soon (lambda () (request-clipboard-text on-text)))))
(register! 'host-door 'open-url open-url)
(register! 'host-door 'open-file open-file)
(register! 'host-door 'trash trash!)
(register! 'host-door 'limited-program
           (lambda (path arguments megabytes)
             (define w (launch-worker path arguments #:memory-limit megabytes))
             (values (worker-subprocess w) (worker-stdout w) (worker-stdin w) (worker-stderr w) (lambda () (worker-memory-limited? w)))))
(register! 'host-door 'flush-to-disk flush-to-disk!)
