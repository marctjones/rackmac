#lang racket/base
;; The kernel's exceptions (docs/KERNEL.md §2 rule 5). Cancel and Stop are values, never one of these.
(require (only-in "line-marks.rkt" line-reached))
(provide (struct-out exn:fail:kernel) (struct-out exn:fail:kernel:unknown)
         (struct-out exn:fail:kernel:refused) (struct-out exn:fail:kernel:refused:asking) (struct-out exn:fail:kernel:owner)
         raise-unknown raise-refused error-line)

(struct exn:fail:kernel exn:fail ())
(struct exn:fail:kernel:unknown exn:fail:kernel ())    ; no such entry
(struct exn:fail:kernel:refused exn:fail:kernel ())    ; a filter or the trust layer refused
;; The person is asked first, and what was refused is done again when they allow it (permission.rkt).
(struct exn:fail:kernel:refused:asking exn:fail:kernel:refused ())
;; An owner's code failed: who, and what it raised (or #f when it was ended from outside). The invoker has already
;; reported it, so whoever catches it does not report it again.
(struct exn:fail:kernel:owner exn:fail:kernel (owner cause))

(define ((raiser make) fmt . args) (raise (make (apply format fmt args) (current-continuation-marks))))
(define raise-unknown (raiser exn:fail:kernel:unknown))
(define raise-refused (raiser exn:fail:kernel:refused))

;; Where in a part it went wrong: the name of the part's file and the line, as a pair, or #f when that is not known. What is wrong with the
;; text is where Racket says; what went wrong while it ran is at the line that ran, in a part that is not one of Rackmac's own (line-marks.rkt).
(define (error-line e)
  (cond
    [(exn:fail:kernel:owner? e) (error-line (exn:fail:kernel:owner-cause e))]
    [(exn:srclocs? e)
     (define at ((exn:srclocs-accessor e) e))
     (or (for/or ([s (in-list at)]) (and (srcloc-line s) (file-name (srcloc-source s)) (cons (file-name (srcloc-source s)) (srcloc-line s)))) (line-reached e))]
    [else (line-reached e)]))
(define (file-name source)
  (cond [(string? source) source]
        [(path? source) (let-values ([(_base name _dir?) (split-path source)]) (and (path? name) (path->string name)))]
        [else #f]))
