#lang racket/base
;; The programs that parts have running (docs/KERNEL.md §9.5), as entries of the registry, so that Stop can end them also when the command
;; that started one has long returned. No part can add an entry here, or read one.
(require "ambient.rkt" "errors.rkt" "register.rkt" "registry.rkt" "scope.rkt")
(provide watch-program! running-programs stop-programs!)

;; part: the id of the one whose grant it was started with. means: the custodian that owns the program and what reads from it.
(struct running (part path means) #:authentic #:sealed)
(define-registry-kind running-program
  #:key symbol? #:value running? #:combine 'all #:access 'kernel #:doc "A program that a part has running.")

(define most-programs 8)     ; of one part at a time

;; process: the subprocess, which belongs to `means`. It is ended with the run that it was started in, when that is stopped, and its entry
;; goes when it has ended.
(define (watch-program! part path process means)
  (when (>= (for/sum ([r (in-list (all-running))]) (if (eq? (running-part r) part) 1 0)) most-programs)
    (raise-refused "~a may have ~a programs running at a time" part most-programs))
  (define run-stopped (handle-evt (run-stopped-evt) (lambda (_) (custodian-shutdown-all means))))
  (define shut-down (make-custodian-box means #t))
  (call-in-kernel
   (lambda ()
     (define id (register! 'running-program (gensym 'program) (running part path means)))
     (thread (lambda ()
               (sync process shut-down run-stopped)
               (unregister! id)))))
  (void))

(define (all-running) (map entry-value (entries-of (current-registry) 'running-program)))
;; Whose they are and which, the newest first.
(define (running-programs) (for/list ([r (in-list (all-running))]) (cons (running-part r) (running-path r))))
(define (stop-programs!)
  (when (held? (current-owner)) (raise-refused "~a may not stop the programs of others" (owner-id (current-owner))))
  (for ([r (in-list (all-running))]) (custodian-shutdown-all (running-means r))))
