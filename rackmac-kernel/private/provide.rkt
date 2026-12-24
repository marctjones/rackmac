#lang racket/base
;; Who provides a service (docs/REDESIGN.md §3.3, §3.12). A part offers itself with provide-service!, which takes the grant
;; to. For a service with a cell the kernel then appoints one provider, on trial until the person accepts it.
(require "ambient.rkt" "cell.rkt" "errors.rkt" "grant.rkt" "register.rkt" "registry.rkt" "scope.rkt" "service.rkt")
(provide offer-service! appoint-provider! accept-provider! restore-provider! appointed-provider)

(define (slot-of name)
  (define e (newest-entry (current-registry) 'service-slot name))
  (if e (entry-value e) (raise-unknown "there is no service named ~a" name)))
(define (cell-of name) (or (service-slot-cell (slot-of name)) (raise-refused "the service ~a has no cell, so nobody is appointed to it" name)))

;; As the owner that is running. implementation: a procedure, or an immutable hasheq of them by operation. Gives the grant for
;; the service's cell, which opens it once this provider is appointed, or #f when the service has none.
(define (offer-service! name implementation)
  (define o (current-owner))
  (define cell (service-slot-cell (slot-of name)))
  (define g (and cell (make-cell-grant cell o)))
  (void (register!* 'service name (provider (owner-id o) implementation (symbol->string (owner-id o)) g) #:scope everywhere))
  g)

;; ---- the kernel's ---------------------------------------------------------------------------------

(define (only-kernel who) (when (held? (current-owner)) (raise-refused "~a: ~a may not" who (owner-id (current-owner)))))
(define (offer-of o name)
  (or (for/first ([e (in-list (entries-for (current-registry) 'service name))] #:when (eq? (entry-owner e) o)) (entry-value e))
      (raise-refused "~a does not offer the service ~a" (owner-id o) name)))

;; The part's grants are what was approved for its content, so this is where the approval is asked for. On trial, the value
;; from before and the calls from now on are kept; the kernel's own file must not name the part before accept-provider!.
(define (appoint-provider! o name #:on-trial? [on-trial? #t])
  (only-kernel 'appoint-provider!)
  (need! o (list 'provide name) (format "provide the service ~a" name))
  (cell-appoint! (cell-of name) (provider-cell-grant (offer-of o name)) #:on-trial? on-trial?))
(define (appointed-provider name) (cell-provider (cell-of name)))

(define (accept-provider! name)
  (only-kernel 'accept-provider!)
  (cell-accept! (cell-of name)))

;; Gives the service back to an earlier provider, loaded again if it was ended: from the value before the trial, it plays the
;; kept calls. They go to it directly, and so are not kept a second time. Gives those that no longer fit; the trial goes on
;; until accept-provider!, once the person saw them.
(define (restore-provider! o name)
  (only-kernel 'restore-provider!)
  (need! o (list 'provide name) (format "provide the service ~a" name))
  (define offer (offer-of o name))
  (define implementation (provider-implementation offer))
  (define (play call)
    (apply (if (hash? implementation) (hash-ref implementation (car call)) implementation) (cdr call)))
  (cell-take-back! (cell-of name) (provider-cell-grant offer) play))
