#lang racket/base
;; The store's box: the workspace, with the log of the commits that made it and of the runs (docs/KERNEL.md §4.4, §4.6,
;; §10.1). They are one value in one box so that a commit is one compare-and-set: a loop thread killed by Stop leaves
;; either all of a commit or none of it. Only store.rkt and loop.rkt write it, on the loop's thread.
(require racket/treelist "value.rkt")
(provide (struct-out kstate) (struct-out commit) (struct-out run)
         current-kstate current-workspace kstate-replace! store-evt)

;; One committed transaction. before, after: the workspace on each side. time: milliseconds, from the clock service.
(struct commit (seq transaction inverse before after time) #:transparent)
;; One finished run of a command.
(struct run (id invocation owner started) #:transparent)

(struct kstate (workspace commits runs next-run changed) #:authentic)

(define the-store (box (kstate empty-workspace (treelist) (treelist) 1 (make-semaphore))))
(define (current-kstate) (unbox the-store))
(define (current-workspace) (kstate-workspace (unbox the-store)))

;; old must be the state that was read: another writer would be a bug, and fails loudly here.
(define (kstate-replace! old #:workspace [workspace (kstate-workspace old)] #:commits [commits (kstate-commits old)]
                         #:runs [runs (kstate-runs old)] #:next-run [next-run (kstate-next-run old)])
  (define new (kstate workspace commits runs next-run (make-semaphore)))
  (semaphore-post (kstate-changed old))
  (unless (box-cas! the-store old new) (error 'commit! "the store was changed from two places at once"))
  new)

(define (store-evt version)
  (guard-evt
   (lambda ()
     (define s (unbox the-store))
     (if (> (workspace-version (kstate-workspace s)) version)
         (wrap-evt always-evt (lambda (_) (kstate-workspace s)))
         (replace-evt (semaphore-peek-evt (kstate-changed s)) (lambda (_) (store-evt version)))))))
