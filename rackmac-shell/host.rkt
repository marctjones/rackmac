#lang racket/base
;; What the kernel's doors need of the program that has the window (rackmac-kernel/private/doors.rkt): the clipboard, and opening
;; a link or a file with the system. Rally refuses to open a file that would run (#862).
(require (only-in "../rally/main.rkt" call-soon request-clipboard-text)
         (only-in "../rally/rally-platform/rally/platform/files.rkt" open-file open-url)
         "../rackmac-kernel/main.rkt")

;; Rally answers on its own thread only.
(register! 'host-door 'clipboard-text (lambda (on-text) (call-soon (lambda () (request-clipboard-text on-text)))))
(register! 'host-door 'open-url open-url)
(register! 'host-door 'open-file open-file)
