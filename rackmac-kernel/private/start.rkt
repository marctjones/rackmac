#lang racket/base
;; Loading the parts at a start (docs/REDESIGN.md §3.3, §3.7): the shipped ones, then those the person approved, with the
;; provider the person chose for each service. In safe mode the shipped ones, and nothing that the person approved or chose.
(require "ambient.rkt" "errors.rkt" "home.rkt" "invoker.rkt" "kernel-file.rkt" "grant.rkt" "loader.rkt" "part.rkt" "provide.rkt" "question.rkt"
         "register.rkt" "registry.rkt" "service.rkt")
(provide load-parts! load-part-again!)

;; Paths, each loaded in its turn: a part that others call while they start comes before them. Gives the parts that are loaded,
;; and a question for each that is not approved, for the window to ask. One that fails is reported and stops no other.
(define (load-parts! shipped #:person [person '()] #:installed [installed '()])
  (unless (current-home) (raise-refused "load-parts!: set-kernel-home! comes first"))
  (define safe? (safe-mode?))
  (define-values (file problem) (if safe? (values empty-kernel-file #f) (read-kernel-file (home-file (current-home)))))
  (when problem (say! 'the-kernel-file (format "nothing that was approved is loaded: ~a" problem) #f))
  (collect-garbage 'minor)   ; memory is owed from loading the kernel, and a large collection would come in the middle
  (define (outcomes paths from)
    (for/list ([p (in-list paths)]) (load-or-ask p from file)))
  (define all (append (outcomes shipped 'shipped)
                      (if safe? '() (append (outcomes installed 'installed) (outcomes person 'person)))))
  (values (filter part? all) (filter question? all)))

;; A part, a question, or #f when it failed or is turned off.
(define (load-or-ask path from file)
  (with-handlers ([exn:fail? (lambda (e) (say! path (exn-message e) e) #f)])
    (define full (simplify-path (path->complete-path path)))
    (define written (read-part-source full))
    (define approval (kernel-file-approval file (part-source-hash written)))
    (cond
      [(and (not (eq? from 'shipped)) (kernel-file-off? file (part-manifest-id (part-source-manifest written)))) #f]
      [(or approval (eq? from 'shipped))
       (define p (load-source! full written #:from from #:approval (and (not (eq? from 'shipped)) approval)))
       (appoint-for-services! p file)
       p]
      [else (source-question file full written)])))

;; Loads a part that the person has just approved, or turned on, and ends the one of that name that is loaded, if there is one. That one goes on
;; until the new one has started, and stays when it fails. A service with a cell that the old one provided, or that the person chose
;; this part for, is the new one's, on trial.
(define (load-part-again! path #:from from #:approval approval)
  (define p (load-part! path #:from from #:approval approval))
  (define o (part-owner p))
  (define old (filter (lambda (x) (and (same-owner? x o) (not (eq? x o)))) (loaded-owners)))
  (with-handlers ([exn:fail? (lambda (e) (unload! o) (raise e))])
    (for* ([request (in-list (map provided->request (part-manifest-provides (part-declaration p))))]
           [service (in-value (cadr request))] #:when (has-cell? service))
      (when (or (memq (appointed-provider service) old) (eq? (kernel-file-provider (home-kernel-file) service) (owner-id o)))
        (appoint-provider! o service))))
  (for-each unload! old)
  p)

;; The shipped part is the one that is brought when nobody provides a service. One with a cell has one provider: the person's
;; choice, or a shipped part until that is loaded. Neither is on trial, since only one that was accepted is in the file.
(define (appoint-for-services! p file)
  (define o (part-owner p))
  (for* ([request (in-list (map provided->request (part-manifest-provides (part-declaration p))))]
         [service (in-value (cadr request))])
    (define shipped? (eq? (owner-from o) 'shipped))
    (when shipped? (ship-provider! service (owner-id o) (lambda () (shipped-owner o))))
    (when (and (has-cell? service)
               (or (eq? (kernel-file-provider file service) (owner-id o))
                   (and shipped? (not (appointed-provider service)))))
      (with-handlers ([exn:fail? (lambda (e) (say! service (exn-message e) e))])
        (appoint-provider! o service #:on-trial? #f)))))
;; The shipped part as it is loaded now, or loaded again when it was ended.
(define (shipped-owner o)
  (or (for/first ([x (in-list (loaded-owners))] #:when (and (same-owner? x o) (eq? (owner-from x) 'shipped))) x)
      (part-owner (load-part! (owner-source o) #:from 'shipped))))
(define (has-cell? service)
  (define e (newest-entry (current-registry) 'service-slot service))
  (and e (service-slot-cell (entry-value e)) #t))

(define (say! subject message detail) (report! (report 'load-failed kernel-owner subject message detail)))
