#lang racket/base
;; The kernel's exceptions (docs/KERNEL.md §2 rule 5). Cancel and Stop are values, never one of these.
(provide (struct-out exn:fail:kernel) (struct-out exn:fail:kernel:stale) (struct-out exn:fail:kernel:unknown)
         (struct-out exn:fail:kernel:refused) (struct-out exn:fail:kernel:owner)
         raise-stale raise-unknown raise-refused)

(struct exn:fail:kernel exn:fail ())
(struct exn:fail:kernel:stale exn:fail:kernel ())      ; a commit against a version that has moved on
(struct exn:fail:kernel:unknown exn:fail:kernel ())    ; no such entry
(struct exn:fail:kernel:refused exn:fail:kernel ())    ; a filter or the trust layer refused
;; An owner's code failed: who, and what it raised (or #f when it was ended from outside). The invoker has already
;; reported it, so whoever catches it does not report it again.
(struct exn:fail:kernel:owner exn:fail:kernel (owner cause))

(define ((raiser make) fmt . args) (raise (make (apply format fmt args) (current-continuation-marks))))
(define raise-stale (raiser exn:fail:kernel:stale))
(define raise-unknown (raiser exn:fail:kernel:unknown))
(define raise-refused (raiser exn:fail:kernel:refused))
