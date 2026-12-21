#lang racket/base
;; What a replaceable service is to the kernel (docs/KERNEL.md §7.6.1): a slot, and providers offered for it.
(provide (struct-out service-slot) (struct-out provider) (struct-out report) report-levels)

;; contract: what an implementation must satisfy: a procedure, or an immutable hasheq of procedures by operation name.
;; default: an implementation that is always there. deadline: milliseconds one operation may take.
(struct service-slot (name contract default deadline scopes doc) #:transparent)
(struct provider (name implementation title) #:transparent)

;; What the reporter is told. subject: the command, kind or entry it is about. detail: any value, for Explain.
(struct report (level owner subject message detail) #:transparent)
(define report-levels '(error refused slow stopped load-failed info))
