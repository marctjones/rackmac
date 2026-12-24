#lang racket/base
;; What the kernel's doors need of the program that has the window (rackmac-kernel/private/doors.rkt): the clipboard, opening
;; a link or a file with the system, the trash, and flushing a file to the disk. Rally refuses to open a file that would run (#862).
(require (only-in "../rally/main.rkt" call-soon request-clipboard-text)
         (only-in "../rally/rally-platform/rally/platform/files.rkt" open-file open-url trash!)
         "../rackmac-kernel/main.rkt" "flush.rkt")

;; Rally answers on its own thread only.
(register! 'host-door 'clipboard-text (lambda (on-text) (call-soon (lambda () (request-clipboard-text on-text)))))
(register! 'host-door 'open-url open-url)
(register! 'host-door 'open-file open-file)
(register! 'host-door 'trash trash!)
(register! 'host-door 'flush-to-disk flush-to-disk!)
