#lang racket/base
;; The store's box: the workspace, with the log of the commits that made it and of the runs (docs/KERNEL.md §4.4, §4.6,
;; §10.1). They are one value in one box so that a commit is one compare-and-set: a loop thread killed by Stop leaves
;; either all of a commit or none of it. Only store.rkt and loop.rkt write it, on the loop's thread.
(require racket/treelist "value.rkt" "settings.rkt")
(provide (struct-out kstate) (struct-out commit) (struct-out run)
         current-kstate current-workspace kstate-replace! kstate-fence! store-evt)

;; One committed transaction. before, after: the workspace on each side. time: milliseconds, from the clock service.
(struct commit (seq transaction inverse before after time) #:transparent)
;; One finished run of a command. repeatable?: whether Repeat may take it (the palette itself never is).
(struct run (id invocation owner started repeatable?) #:transparent)

(struct kstate (workspace commits runs next-run changed) #:authentic)

;; The settings document is there before anything else (§3.6). It is in no list of open documents: `order` leaves it out.
(define first-workspace
  (struct-copy workspace empty-workspace
               [documents (hash settings-docref (new-document-record settings-docref 'settings (settings-value '()) #f))]))
(define the-store (box (kstate first-workspace (treelist) (treelist) 1 (make-semaphore))))
(define (current-kstate) (unbox the-store))
(define (current-workspace) (kstate-workspace (unbox the-store)))

;; Whether new took the place of old, the state that was read. box-cas! may also fail for no reason (on an ARM processor,
;; once in some millions); then the box still holds old, and it is tried again (#924).
(define (swapped? old new)
  (semaphore-post (kstate-changed old))
  (let swap ()
    (cond [(box-cas! the-store old new) #t]
          [(eq? (unbox the-store) old) (swap)]
          [else #f])))

;; Another writer would be a bug, and fails loudly here.
(define (kstate-replace! old #:workspace [workspace (kstate-workspace old)] #:commits [commits (kstate-commits old)]
                         #:runs [runs (kstate-runs old)] #:next-run [next-run (kstate-next-run old)])
  (define new (kstate workspace commits runs next-run (make-semaphore)))
  (unless (swapped? old new) (error 'commit! "the store was changed from two places at once"))
  new)

;; Puts the same state back as a new value, so that whoever read it before can no longer replace it: after Stop killed the
;; loop's thread, code that thread had called may still be running for a moment. It also gives those who wait for a change
;; a fresh semaphore, should the thread have been killed between posting the old one and the swap.
(define (kstate-fence!)
  (define s (current-kstate))
  (unless (swapped? s (struct-copy kstate s [changed (make-semaphore)])) (kstate-fence!)))

(define (store-evt version)
  (guard-evt
   (lambda ()
     (define s (unbox the-store))
     (if (> (workspace-version (kstate-workspace s)) version)
         (wrap-evt always-evt (lambda (_) (kstate-workspace s)))
         (replace-evt (semaphore-peek-evt (kstate-changed s)) (lambda (_) (store-evt version)))))))
