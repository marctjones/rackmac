#lang racket/base
;; Who is running, and in which run (docs/KERNEL.md §2 rule 4). Both are parameters, so a thread or a timer an owner
;; starts still belongs to it. Only kernel modules can set them: the public modules export readers.
(provide (struct-out owner) (struct-out limits) default-limits kernel-custodian kernel-owner person-owner
         owner-rank current-owner (struct-out active-run) current-run call-in-kernel)

;; id: symbol. layer: 'kernel 'service 'trusted 'confined. builtin?: shipped with Rackmac, which only lowers its rank.
;; source: a path, a module path or #f. custodian: owns every thread and port of the owner's code.
(struct owner (id layer builtin? source custodian limits)
  #:authentic
  #:property prop:custom-write (lambda (o port mode) (fprintf port "#<owner:~a>" (owner-id o))))

;; memory: bytes (confined owners only). The rest are milliseconds: a confined callback, a confined command body, loading.
(struct limits (memory callback-ms command-ms load-ms) #:transparent)
(define default-limits (limits (* 256 1024 1024) 100 2000 10000))

;; The kernel's threads and places belong to this custodian, never to whoever first needed one (#866).
(define kernel-custodian (make-custodian))
;; What a kernel thread starts with is what held when the kernel was loaded, so none inherits an extension's owner,
;; security guard or run from the caller that happened to start it.
(define kernel-parameterization (current-parameterization))
(define (call-in-kernel thunk)
  (call-with-parameterization kernel-parameterization
                              (lambda () (parameterize ([current-custodian kernel-custodian]) (thunk)))))

(define kernel-owner (owner 'kernel 'kernel #t #f kernel-custodian default-limits))
(define person-owner (owner 'person 'trusted #f #f (make-custodian kernel-custodian) default-limits))

;; Who wins at equal scope (§8.4). A confined owner has a built-in's rank and loses a tie to it (resolve.rkt).
(define (owner-rank o)
  (cond [(eq? o person-owner) 3]
        [(owner-builtin? o) 0]
        [else (case (owner-layer o) [(trusted) 2] [(service) 1] [else 0])]))

(define current-owner (make-parameter kernel-owner))

;; The run in progress: its number, its command's name, 'person or #f (§4.2), its document, and an event that is
;; ready once the run has been stopped, which its tasks watch.
(struct active-run (id command event document stopped) #:authentic)
(define current-run (make-parameter #f))
