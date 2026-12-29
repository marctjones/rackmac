#lang racket/base
;; What a person types to try something inside a part (docs/KERNEL.md §9.8, rackmac #684). It is compiled and run as the part's own code is, in the
;; part's main module, so it has the names of that module, the part language with its list of libraries, and the part's grants, and no more. The
;; person who types it has approved it by that. No part gets here.
(require racket/path "ambient.rkt" "errors.rkt" "part.rkt" "part-forms.rkt" "space.rkt")
(provide try-in-part)

;; Runs the text's expressions and definitions one after the other. What they print goes to `out`, and so does each result, as `print` has it. Gives
;; #f; or, when something is raised, which ends it, a pair of the message and of where in the part that was, as error-line has it. It takes as long
;; as it takes: ending the thread that called it ends it. A mistake here is none of the part's, so the part is not turned off for it; the limit
;; on its memory holds.
(define (try-in-part o text out)
  (when (held? (current-owner)) (raise-refused "~a may not run code as another" (owner-id (current-owner))))
  (unless (held? o) (raise-refused "~a is not a part" (owner-id o)))
  (when (owner-ended? o) (raise-refused "~a is not loaded" (owner-id o)))
  (define main (main-of o))
  (define in (open-input-string text))
  (port-count-lines! in)
  ;; Runs as the part, but for reading and compiling, which its guard would refuse the libraries of macros.
  (define (try-all)
    (define its (current-space))
    (define inside
      (call-in-kernel
       (lambda ()
         (in-space its
           (lambda ()
             (unless (module-declared? main #f) (raise-refused "the files of ~a have changed: load it again" (owner-id o)))
             (module->namespace main))))))
    (let next ()
      (define compiled
        (call-in-kernel
         (lambda ()
           (define form (read-form 'console in))
           (if (eof-object? form) form (in-space its (lambda () (compile-tried form inside)))))))
      (unless (eof-object? compiled)
        (parameterize ([current-namespace inside] [current-output-port out] [current-error-port out])
          (call-with-values (lambda () (eval compiled))
                            (lambda results (for ([r (in-list results)] #:unless (void? r)) (print r) (newline)))))
        (next))))
  ((owner-enter o)
   (lambda ()
     (with-handlers ([(lambda (e) (not (exn:break? e)))
                      (lambda (e) (cons (if (exn? e) (exn-message e) "It raised something that is not an exception.") (error-line e)))])
       (try-all)
       #f))
   #f 'try))

;; Its main module, by the name that it has in its namespace: a part in ordinary Racket goes by its files' paths (part.rkt).
(define (main-of o)
  (define source (owner-source o))
  (define name (part-manifest-main (part-source-manifest (read-part-source source))))
  (if (holds-full? o)
      (build-path (if (directory-exists? source) source (path-only source)) name)
      (list 'quote (string->symbol name))))
(define (holds-full? o) (hash-has-key? (owner-grants o) '(full)))
