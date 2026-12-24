#lang racket/base
;; Where this run of Rackmac keeps what is the kernel's: said once, before any part is loaded. It is an entry of the registry
;; that only the kernel can add, so it is read wherever a part is loaded or a door is used.
(require "ambient.rkt" "errors.rkt" "library-roots.rkt" "register.rkt" "registry.rkt")
(provide home? home-file home-shipped home-kept home-safe? set-kernel-home! current-home safe-mode? never-granted)

;; file: the kernel's own file (kernel-file.rkt). shipped: the folder that the shipped parts are in; one from there is shipped,
;; and no other is. kept: where parts are kept compiled, or #f. never: files and folders that no part is given. safe?: only
;; shipped parts load, and what the person approved or chose is not looked at (docs/REDESIGN.md §3.7).
(struct home (file shipped kept never safe?) #:authentic)
(define-registry-kind kernel-home
  #:key symbol? #:value home? #:access 'kernel
  #:doc "Where the kernel's own file and the shipped parts are, and whether Rackmac was started in safe mode.")

(define (set-kernel-home! #:file file #:shipped shipped #:kept-in [kept #f] #:never [never '()] #:safe? [safe? #f])
  (when (current-home) (raise-refused "set-kernel-home!: it was said before"))
  (when (ormap held? (loaded-owners)) (raise-refused "set-kernel-home!: a part is loaded already"))
  (define (full p) (simplify-path (path->complete-path p)))
  (void (register! 'kernel-home 'home (home (full file) (full shipped) (and kept (full kept)) (map full never) safe?))))
(define (current-home)
  (define e (newest-entry (current-registry) 'kernel-home 'home))
  (and e (entry-value e)))
(define (safe-mode?) (let ([h (current-home)]) (and h (home-safe? h) #t)))

;; Files and folders that no part is given, whatever was approved (docs/TRUST.md §9.5): the folder of the kernel's file, with
;; the approvals; the parts; the kept forms, which run as the kernel's own code; the kernel and Racket's libraries; and what
;; the program added. Paths, not resolved.
(define kernel-folder
  (let ([source (variable-reference->module-source (#%variable-reference))])
    (if (path? source) (let-values ([(folder _name _dir?) (split-path source)]) (list (simplify-path (build-path folder 'up)))) '())))
(define (never-granted)
  (define h (current-home))
  (define (folder-of file) (let-values ([(folder _name _dir?) (split-path file)]) folder))
  (append kernel-folder (library-folders)
          (if h
              (append (list (folder-of (home-file h)) (home-shipped h)) (if (home-kept h) (list (home-kept h)) '()) (home-never h))
              '())))
