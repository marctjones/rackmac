#lang racket/base
;; The loader's safe reads and actions, for core code that may not require eval.rkt (fast-path rule 1: eval.rkt is on
;; the private list). Base's Reload Extensions, List Extensions, Run Selection and Run Document use this.
;; Nothing here returns an extension record: owner.rkt is public and exports `unload-extension!` and the record's
;; mutators, so a record in a person's hands could unload anything. What comes back are immutable copies.
(require racket/contract racket/list "eval.rkt" "owner.rkt")
(provide (contract-out
          [extension-infos (-> (listof extension-info/c))]
          [reload-extensions! (-> void?)]
          [eval-string (-> string? any)]))

;; name, path, meta and counts of one loaded extension, as an immutable hash with immutable copies inside.
(define extension-info/c (and/c hash? immutable?))

;; Copies all the way down: a hash inside is copied too, so no table of the record's own is shared.
(define (deep-copy v)
  (cond [(hash? v) (for/hasheq ([(k x) (in-hash v)]) (values k (deep-copy x)))]
        [(pair? v) (cons (deep-copy (car v)) (deep-copy (cdr v)))]
        [(string? v) (string->immutable-string v)]
        [else v]))

(define (extension-infos)
  (for/list ([e (in-list (loaded-extensions))])
    (hasheq 'name (extension-name e)
            'path (extension-path e)
            'meta (deep-copy (extension-meta e))
            'counts (deep-copy (extension-counts e)))))

;; Reload Extensions. An init.rkt that called this at its top level would reload itself without end.
(define (reload-extensions!)
  (when (current-extension)
    (error 'reload-extensions! "cannot reload extensions while one is loading"))
  (load-init!)
  (void))
