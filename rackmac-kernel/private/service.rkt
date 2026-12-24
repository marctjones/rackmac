#lang racket/base
;; What a replaceable service is to the kernel (docs/KERNEL.md §7.6.1): a slot, and providers offered for it.
(require "cell.rkt")
(provide (struct-out service-slot) make-service-slot (struct-out operation) operation-of
         (struct-out service-call) (struct-out provider) (struct-out report) report-levels)

;; contract: what an implementation must satisfy: a procedure, or an immutable hasheq of procedures by operation name.
;; default: an implementation that is always there, or #f when only parts provide the service: always so with a cell, whose
;; value only its provider understands. deadline: milliseconds one operation may take. operations: name -> operation, for those that are not as
;; operation-of says. cell: where the provider's value is kept, or #f.
;; provider-needs: requests that a part must have been given to provide it, for what the service hands it without asking.
;; follows: the service whose value this one's was made from, so that the two go back together, or #f.
(struct service-slot (name contract default deadline scopes doc operations cell follows provider-needs) #:transparent)

;; needs: the request that a part must have been given to call it, or 'anyone, or #f for (call (service <name>)).
;; kept?: whether a call is kept while a provider is on trial, to be played again: not for one that only reads.
(struct operation (needs kept?) #:transparent)
(define usual (operation #f #t))
(define (operation-of slot name) (hash-ref (service-slot-operations slot) name usual))

;; cell-form: the outer shape of the kept value, as data (cell.rkt); with it the service has a cell.
(define (make-service-slot name contract default #:doc doc #:deadline [deadline 20] #:scopes [scopes '(everywhere)]
                           #:operations [operations (hasheq)] #:cell-form [form #f] #:cell-value [value #f] #:follows [follows #f]
                           #:provider-needs [needs '()])
  (service-slot name contract default deadline scopes doc operations (and form (make-cell name value #:form form)) follows needs))

;; A call as it is kept during a trial. from: its provenance (ambient.rkt).
(struct service-call (operation arguments from) #:transparent)

;; cell-grant: what opens the service's cell once this provider is appointed, or #f.
(struct provider (name implementation title cell-grant) #:transparent)

;; What the reporter is told. subject: the command, kind or entry it is about. detail: any value, for Explain.
(struct report (level owner subject message detail) #:transparent)
(define report-levels '(error refused slow stopped load-failed info))
