#lang racket/base
;; What a person runs inside a part that is loaded (docs/KERNEL.md §9.8, rackmac #684): what they type to try it, and a definition of a program that they changed
;; (docs/REDESIGN.md §3.10). It is compiled and run as the part's own code is, in one of the part's modules, so it has the names of that module, the part
;; language with its list of libraries, and the part's grants, and no more. The person who runs it has approved it by that. No part gets here.
(require racket/contract/base racket/list racket/path
         "ambient.rkt" "errors.rkt" "live.rkt" "part.rkt" "part-forms.rkt" "register.rkt" "registry.rkt" "scope.rkt" "space.rkt")
(provide try-in-part (struct-out live-change) live-changes take-back-change! keep-written! loaded-hash)

;; What is other in a part than when it was loaded, since a person ran it. module: the part's module that it is in. name: what was defined, or #f for an
;; expression that registered something. text: what was run. before: what the part had in its place when it was loaded, or #f. entries: the ids of what it registered.
(struct live-change (module name text before entries) #:transparent)
;; Entries, so that they go with the part, and so that whoever shows them hears of each.
(define-registry-kind live-change
  #:key any/c #:value live-change? #:role 'data #:access 'kernel #:doc "Something that a person changed in a part while it runs.")
(define (add-for! o kind key value) (void (registry-swap! (lambda (r) (registry-add r kind key value everywhere o #f #f)))))
;; The files of the part as they were when it was loaded.
(define (keep-written! o written) (keep-with-functions! o 'as-loaded written))
;; Of the files that it was loaded from, or #f when it is not a part of the person's.
(define (loaded-hash o) (let ([w (kept-with-functions o 'as-loaded)]) (and w (part-source-hash w))))
(define (own-entry o kind key) (findf (lambda (e) (eq? (entry-owner e) o)) (entries-for (current-registry) kind key)))
(define (remove! es) (registry-swap! (lambda (r) (values (registry-remove r (filter (lambda (e) (hash-has-key? (registry-entries r) (entry-id e))) es)) (void)))))
;; The newest first.
(define (live-changes o) (map entry-value (filter (lambda (e) (eq? (entry-owner e) o)) (entries-of (current-registry) 'live-change))))

;; Runs the text's expressions and definitions one after the other. What they print goes to `out`, and so does each result, as `print` has it. Gives
;; #f; or, when something is raised, which ends it, a pair of the message and of where in the part that was, as error-line has it. It takes as long
;; as it takes: ending the thread that called it ends it. A mistake here is none of the part's, so the part is not turned off for it; the limit
;; on its memory holds. module: the one it runs in, the main one when it is #f. source, line: the file that the text is from, for the place of an error, and the
;; line it begins at there.
(define (try-in-part o text out #:module [module #f] #:source [source #f] #:line [line 1])
  (run-in-part o text out module source line #t))

(define (run-in-part o text out module source line note?)
  (when (held? (current-owner)) (raise-refused "~a may not run code as another" (owner-id (current-owner))))
  (unless (held? o) (raise-refused "~a is not a part" (owner-id o)))
  (when (owner-ended? o) (raise-refused "~a is not loaded" (owner-id o)))
  (define-values (name ordinary? inside-of) (module-of o module))
  (define in (open-input-string text))
  (port-count-lines! in)
  (set-port-next-location! in line 0 1)
  ;; Runs as the part, but for reading and compiling, which its guard would refuse the libraries of macros.
  (define (try-all)
    (define its (current-space))
    (define inside
      (call-in-kernel
       (lambda ()
         (in-space its
           (lambda ()
             (unless (module-declared? inside-of #f) (raise-refused "the files of ~a have changed: load it again" (owner-id o)))
             (module->namespace inside-of))))))
    (let next ()
      (define-values (form compiled)
        (call-in-kernel
         (lambda ()
           (define form (read-form (or source 'console) in))
           (values form (if (eof-object? form) form (in-space its (lambda () (compile-tried (if ordinary? form (live-form name form)) inside))))))))
      (unless (eof-object? form)
        (define before (registry-next-id (current-registry)))
        (parameterize ([current-namespace inside] [current-output-port out] [current-error-port out])
          (call-with-values (lambda () (eval compiled))
                            (lambda results (for ([r (in-list results)] #:unless (void? r)) (print r) (newline)))))
        ;; one in ordinary Racket has no definitions that can be found in its text and put back
        (when (and note? (not ordinary?)) (call-in-kernel (lambda () (note-change! o name form (text-of form text) before))))
        (next))))
  ((owner-enter o)
   (lambda ()
     (with-handlers ([(lambda (e) (not (exn:break? e)))
                      (lambda (e) (cons (if (exn? e) (exn-message e) "It raised something that is not an exception.") (error-line e)))])
       (try-all)
       #f))
   #f 'try))
;; The position of a form counts from 1 at the start of the text.
(define (text-of form text) (substring text (sub1 (syntax-position form)) (min (string-length text) (+ (sub1 (syntax-position form)) (syntax-span form)))))

;; The file's name of a module of the part, whether it is in ordinary Racket, and what it goes by in the part's namespace: one in ordinary Racket goes by its files' paths (part.rkt), and its
;; functions are not behind procedures that look them up (live.rkt).
(define (module-of o module)
  (define source (owner-source o))
  (define written (read-part-source source))
  (define name (or module (part-manifest-main (part-source-manifest written))))
  (define ordinary? (and (hash-has-key? (owner-grants o) '(full)) (ordinary-part? written)))
  (values name ordinary?
          (if ordinary?
              (build-path (if (directory-exists? source) source (path-only source)) name)
              (list 'quote (string->symbol name)))))

;; ---- what was changed -------------------------------------------------------------------------------

;; next: the number of the first entry that can be the form's.
(define (note-change! o module form text next)
  (define name (form-name form))
  (define registered
    (for/list ([e (in-list (owner-entries-in (current-registry) o))] #:when (>= (eid-n (entry-id e)) next)) (entry-id e)))
  (when (or name (pair? registered))
    (define key (list module (or name next)))
    (define earlier (own-entry o 'live-change key))
    (when earlier
      (define its (live-change-entries (entry-value earlier)))
      (remove! (cons earlier (filter values (map (lambda (id) (hash-ref (registry-entries (current-registry)) id #f)) its)))))
    (define before (and name (text-as-loaded o module name)))
    (unless (equal? before text) (add-for! o 'live-change key (live-change module name text before registered)))))
;; What the definition said when the part was loaded, or #f.
(define (text-as-loaded o module name)
  (define written (kept-with-functions o 'as-loaded))
  (define theirs (and written (hash-ref (hash-ref (part-source-new written) module #hasheq()) name #f)))
  (define file+content (or theirs (let ([content (and written (hash-ref (part-source-modules written) module #f))]) (and content (cons module content)))))
  (define its (and file+content (findf (lambda (d) (eq? (part-definition-name d) name)) (definitions-in-module (car file+content) (cdr file+content)))))
  (and its (part-definition-text its)))

;; Has the part do again what it did when it was loaded. Gives what try-in-part gives.
(define (take-back-change! o change)
  (define key-is? (lambda (e) (and (eq? (entry-owner e) o) (equal? (entry-value e) change))))
  (define e (findf key-is? (entries-of (current-registry) 'live-change)))
  (define before (live-change-before change))
  (define wrong (and e before (run-in-part o before (open-output-bytes) (live-change-module change) #f 1 #f)))
  (when (and e (not wrong))
    (remove! (cons e (filter values (map (lambda (id) (hash-ref (registry-entries (current-registry)) id #f)) (live-change-entries change))))))
  wrong)
