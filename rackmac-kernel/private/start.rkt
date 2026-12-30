#lang racket/base
;; Loading the parts at a start (docs/REDESIGN.md §3.3, §3.7): the shipped ones, then those the person approved, with the
;; provider the person chose for each service. In safe mode the shipped ones, and nothing that the person approved or chose.
(require racket/list
         "ambient.rkt" "errors.rkt" "home.rkt" "invoker.rkt" "kernel-file.rkt" "kernel-file-now.rkt" "grant.rkt" "live.rkt" "loader.rkt" "owning.rkt" "part.rkt" "provide.rkt" "question.rkt"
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
  (define gone-round (if safe? '() (append-map (lambda (p) (goes-round p file)) (append installed person))))
  (define (outcomes paths from)
    (for/list ([p (in-list paths)]) (load-or-ask p from file gone-round)))
  (define all (append (outcomes shipped 'shipped)
                      (if safe? '() (append (outcomes installed 'installed) (outcomes person 'person)))))
  (values (filter part? all) (filter question? all)))

;; A part, a question, or #f when it failed or is turned off.
(define (load-or-ask path from file gone-round)
  (with-handlers ([exn:fail? (lambda (e) (say! path (exn-message e) e) #f)])
    (define full (simplify-path (path->complete-path path)))
    (define written (read-part-source full))
    (define shipped? (eq? from 'shipped))
    (define asks (and (not shipped?) (source-question file full written)))
    (define approval (and (not shipped?) (not asks) (standing-approval file written full)))
    (cond
      [(and (not shipped?) (kernel-file-off? file (part-manifest-id (part-source-manifest written)))) #f]
      [asks asks]
      [else
       (check-was-kept (part-source-manifest written) file)
       (define p (load-source! full written #:from from #:approval approval #:again (lambda () (void (load-part-again! full #:from from #:approval approval)))
                               #:changeable? (and (memq (part-manifest-id (part-source-manifest written)) gone-round) #t)))
       (appoint-for-services! p file)
       (for-each unload! (others-named p))
       p])))

;; Rackmac's own parts whose functions this one goes round, by what it asks for and the person allowed: they are loaded so that it can (live.rkt). A part that cannot be
;; read is reported when its turn comes.
(define (goes-round path file)
  (with-handlers ([exn:fail? (lambda (_) '())])
    (define full (simplify-path (path->complete-path path)))
    (define written (read-part-source full))
    (define approval (and (not (source-question file full written)) (standing-approval file written full)))
    (if (and approval (not (kernel-file-off? file (part-manifest-id (part-source-manifest written))))) (parts-gone-round (approval-grants approval)) '())))
;; The same for one that is loaded.
(define (gone-round-by o) (if (held? o) (parts-gone-round (hash-keys (owner-grants o))) '()))
;; Has Rackmac's own part of that name loaded again so that its functions can be gone round, unless they can be already. What it provided it goes on providing.
(define (make-changeable! id)
  (define old (findf (lambda (o) (and (eq? (owner-id o) id) (eq? (owner-from o) 'shipped))) (loaded-owners)))
  (when (and old (null? (live-functions old)))
    (define new (load-source! (owner-source old) (read-part-source (owner-source old)) #:from 'shipped #:changeable? #t))
    (define o (part-owner new))
    (with-handlers ([exn:fail? (lambda (e) (unload! o) (raise e))])
      (for ([service (in-list (services-of new))] #:when (and (has-cell? service) (eq? (appointed-provider service) old)))
        (appoint-provider! o service #:on-trial? #f)))
    (unload! old)))

;; The copy of a shipped part that provides a service whose value the kernel keeps was on trial until the person kept it.
(define (check-was-kept manifest file)
  (define id (part-manifest-id manifest))
  (when (and (part-manifest-copy-of manifest)
             (for/or ([request (in-list (map provided->request (part-manifest-provides manifest)))])
               (and (has-cell? (cadr request)) (not (eq? (kernel-file-provider file (cadr request)) id)))))
    (raise-refused "~a was on trial when Rackmac ended, and was not kept, so Rackmac's own is used" id)))
;; What else is loaded under the part's name: the version before, or the shipped part that it is a copy of.
(define (others-named p)
  (define o (part-owner p))
  (filter (lambda (x) (and (same-owner? x o) (not (eq? x o)))) (loaded-owners)))
(define (services-of p) (map cadr (map provided->request (part-manifest-provides (part-declaration p)))))

;; Loads a part that the person has just approved, or turned on, and ends the one of that name that is loaded, if there is one. That one goes on
;; until the new one has started, and stays when it fails. A service with a cell that the old one provided, or that the person chose
;; this part for, is the new one's, on trial.
(define (load-part-again! path #:from from #:approval approval)
  (define p (load-part! path #:from from #:approval approval #:again (lambda () (void (load-part-again! path #:from from #:approval approval)))))
  (define o (part-owner p))
  (define old (others-named p))
  (with-handlers ([exn:fail? (lambda (e) (unload! o) (raise e))])
    (for ([service (in-list (services-of p))] #:when (has-cell? service))
      (when (or (memq (appointed-provider service) old) (eq? (kernel-file-provider (home-kernel-file) service) (owner-id o)))
        (appoint-provider! o service))))
  (for-each unload! old)
  (for ([id (in-list (remove-duplicates (gone-round-by o)))])
    (with-handlers ([exn:fail? (lambda (e) (say! id (exn-message e) e))]) (make-changeable! id)))
  p)

;; The shipped part is the one that is brought when nobody provides a service. One with a cell has one provider: the person's
;; choice, or a shipped part until that is loaded. Neither is on trial, since only one that was accepted is in the file.
(define (appoint-for-services! p file)
  (define o (part-owner p))
  (when (eq? (owner-from o) 'shipped) (void (register! 'shipped-part (owner-id o) (take-back-place o (services-of p)))))
  (for ([service (in-list (services-of p))])
    (define shipped? (eq? (owner-from o) 'shipped))
    (when shipped? (ship-provider! service (owner-id o) (lambda () (shipped-owner o))))
    (when (and (has-cell? service)
               (or (eq? (kernel-file-provider file service) (owner-id o))
                   (and shipped? (not (appointed-provider service)))))
      (with-handlers ([exn:fail? (lambda (e) (say! service (exn-message e) e))])
        (appoint-provider! o service #:on-trial? #f)))))
;; Has the shipped part of o loaded, and gives it the services whose value the kernel keeps and that a copy of it provided: another part that the
;; person chose keeps its own. Gives the changes that no longer fit.
(define ((take-back-place o services))
  (turn-on! (owner-id o))
  (define now (shipped-owner o))
  (define refused
    (append* (for/list ([service (in-list services)] #:when (has-cell? service))
               (define p (appointed-provider service))
               (if (and p (not (eq? p now)) (same-owner? p now)) (give-shipped! now service) '()))))
  (report! (report 'info now (owner-id o) "Rackmac's own part is used now" refused))
  refused)
;; The shipped part as it is loaded now, or loaded again when it was ended.
(define (shipped-owner o)
  (or (for/first ([x (in-list (loaded-owners))] #:when (and (same-owner? x o) (eq? (owner-from x) 'shipped))) x)
      (part-owner (load-source! (owner-source o) (read-part-source (owner-source o)) #:from 'shipped
                                #:changeable? (and (memq (owner-id o) (append-map gone-round-by (loaded-owners))) #t)))))
(define (has-cell? service)
  (define e (newest-entry (current-registry) 'service-slot service))
  (and e (service-slot-cell (entry-value e)) #t))

(define (say! subject message detail) (report! (report 'load-failed kernel-owner subject message detail)))
