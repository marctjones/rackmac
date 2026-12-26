#lang racket/base
;; What a part with the grant (full) requires, as 'rackmac/kernel, to register and call things: the kernel's names that the part
;; language has, for a module in another language.
(require "../private/part-doors.rkt" "../private/doors.rkt" (only-in "../private/compartment.rkt" start-work))
(provide (all-from-out "../private/part-doors.rkt" "../private/doors.rkt") start-work)
