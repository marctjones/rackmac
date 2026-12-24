#lang racket/base
;; Kept cells (docs/REDESIGN.md §3.12): the part computes, the kernel keeps. A cell holds one service's value while the
;; part that provides the service is ended or replaced. The kernel never looks inside the value: documents and undo
;; histories are references to it, which only the part they belong to understands.
;;
;; All a cell holds is one immutable value in one box, so that each step below happens whole or not at all, also when the
;; thread that makes it is killed.
(require "errors.rkt")
(provide make-cell cell? cell-service
         cell-grant? cell-ref cell-swap!
         cell-appoint! cell-on-trial? cell-keep-call! cell-accept! cell-go-back! cell-take-back! (struct-out refused-call))

;; service: symbol. shape?: the outer form of the value, from the service's declaration. ask-at: how many calls a trial
;; keeps before the person is asked. slot: the box, holding a kept.
(struct cell (service shape? ask-at slot) #:authentic #:sealed
  #:property prop:custom-write (lambda (c port mode) (fprintf port "#<cell:~a>" (cell-service c))))
;; What the providing part holds. It is good until the next provider is appointed.
(struct cell-grant (cell) #:authentic #:sealed
  #:property prop:custom-write (lambda (g port mode) (fprintf port "#<cell-grant:~a>" (cell-service (cell-grant-cell g)))))

;; grant: the one that works now, or #f before the first provider. trial: a trial, or #f.
(struct kept (value grant trial) #:authentic)
;; before: the value from before the replacement. calls: what was asked of the service since, newest first.
(struct trial (before calls count) #:authentic)

(define (make-cell service value #:shape [shape? (lambda (v) #t)] #:ask-at [ask-at 100000])
  (define c (cell service shape? ask-at (box (kept value #f #f))))
  (check-shape c value)
  c)

;; f: from what is kept to what is to be kept, or #f to leave it. It is pure, since it runs again when another step came
;; first or when box-cas! failed for no reason, as it may on an ARM processor (#924). Gives what is kept now, or #f.
(define (update! c f)
  (let retry ()
    (define old (unbox (cell-slot c)))
    (define new (f old))
    (cond [(not new) #f]
          [(box-cas! (cell-slot c) old new) new]
          [else (retry)])))

(define (check-shape c value)
  (unless ((cell-shape? c) value)
    (raise-refused "the value for the ~a service does not have the form the service declares" (cell-service c))))
(define (check-grant g k)
  (unless (eq? g (kept-grant k))
    (raise-refused "this part no longer provides the ~a service" (cell-service (cell-grant-cell g)))))

;; ---- for the part that provides the service --------------------------------------------------------

(define (cell-ref g)
  (define k (unbox (cell-slot (cell-grant-cell g))))
  (check-grant g k)
  (kept-value k))

;; #f only when the cell no longer holds `old`: another swap came first.
(define (cell-swap! g old new)
  (define c (cell-grant-cell g))
  (check-shape c new)
  (and (update! c (lambda (k)
                    (check-grant g k)
                    (and (eq? (kept-value k) old) (kept new g (kept-trial k)))))
       #t))

;; ---- for the kernel -------------------------------------------------------------------------------

;; Gives the cell to a provider: a new grant, and the earlier one stops working. On trial, the value of now and the calls
;; from now on are kept. A provider appointed while a trial runs joins it: the value from before stays the one the person
;; last accepted, never one that a part on trial made.
(define (cell-appoint! c #:on-trial? [on-trial? #f])
  (define g (cell-grant c))
  (update! c (lambda (k)
               (define t (kept-trial k))
               (when (and t (not on-trial?))
                 (raise-refused "the ~a service is on trial: accept it or go back first" (cell-service c)))
               (kept (kept-value k) g (or t (and on-trial? (trial (kept-value k) '() 0))))))
  g)

(define (cell-on-trial? c) (and (kept-trial (unbox (cell-slot c))) #t))

;; Keeps a call during a trial. It is kept before the part is entered, so that a call the part hangs in is kept too.
;; Gives #f when there is no trial, 'kept, or 'ask when it is kept and the person is now to accept or go back. No call is
;; ever left out: one missing would make the later ones not fit when they are played again.
(define (cell-keep-call! c call)
  (define k
    (update! c (lambda (k)
                 (define t (kept-trial k))
                 (and t (kept (kept-value k) (kept-grant k)
                              (trial (trial-before t) (cons call (trial-calls t)) (add1 (trial-count t))))))))
  (and k (if (>= (trial-count (kept-trial k)) (cell-ask-at c)) 'ask 'kept)))

;; Ends a trial, if there is one: the value of now stays, and the one from before and the calls are dropped.
(define (cell-accept! c)
  (update! c (lambda (k) (and (kept-trial k) (kept (kept-value k) (kept-grant k) #f))))
  (void))

;; Puts the value from before back, for a new provider: its grant, and the calls to play again, oldest first. The trial
;; goes on until cell-accept!, so if this provider fails while they are played, going back can be done again.
(define (cell-go-back! c)
  (define g (cell-grant c))
  (define k
    (update! c (lambda (k)
                 (define t (or (kept-trial k) (raise-refused "the ~a service is not on trial" (cell-service c))))
                 (kept (trial-before t) g t))))
  (values g (reverse (trial-calls (kept-trial k)))))

;; call: as it was kept. reason: the exception that refused it.
(struct refused-call (call reason) #:transparent)

;; Goes back, and has the built-in part play the calls again. start: from the grant to a procedure that makes one kept
;; call; it enters the part, so the deadline is there. Gives the calls that no longer fit, for the person to see. The
;; caller ends the trial with cell-accept! once they were shown. The calls played are still kept, so `start` must not keep
;; them again with cell-keep-call!.
(define (cell-take-back! c start)
  (define-values (g calls) (cell-go-back! c))
  (define play (start g))
  (for*/list ([call (in-list calls)]
              [reason (in-value (with-handlers ([exn:fail? values]) (play call) #f))]
              #:when reason)
    (refused-call call reason)))
