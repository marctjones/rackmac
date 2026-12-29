#lang racket/base
;; A signal that changes when an entry is added to the registry or taken away, for what the window computes from it; and one of where
;; a view is, so that what depends on no more than that is not computed at each key.
(require racket/contract/base (only-in "../rally/rally/main.rkt" computed signal signal? signal-peek signal-post! signal-ref) "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide (contract-out
          [registry-signal (-> signal?)]
          ;; plan: what is made of the scope chain of a view, for the resolver alone: again when the chain's scopes or the registry change.
          ;; view-in: that view, of a workspace. Of what plan gives, another value is told only when it differs.
          [following (-> (-> scope-chain? any/c) (-> workspace? (or/c #f view-id?)) signal?)]
          ;; What tells who provides a service there: another value when that may be somebody else.
          [provider-of (-> symbol? scope-chain? any/c)]
          ;; Another value when a function of a part was given another definition while the part goes on, or something goes round one or no longer does: for whoever
          ;; keeps what a part worked out.
          [functions-now (-> list?)]
          [chain-at (-> workspace? (or/c #f view-id?) scope-chain?)]))

(define (chain-at w view) (scope-chain w (current-registry) view))
(define (following plan view-in)
  (define changes (registry-signal))
  (define place
    (computed (lambda ()
                (define generation (signal-ref changes))
                (define w (signal-ref workspace-signal))
                (cons generation (scope-chain-levels (chain-at w (view-in w)))))
              #:equal? equal?))
  (computed (lambda ()
              (signal-ref place)
              (define w (signal-peek workspace-signal))
              (plan (chain-at w (view-in w))))
            #:equal? equal?))
(define (provider-of service chain)
  (cons (setting-ref (string->symbol (format "services.~a" service)) chain) (map entry-id (registry-entries 'service service))))

(define (functions-now)
  (append (map entry-id (registry-entries 'live-change))
          (for/list ([e (in-list (registry-entries 'wrap))] #:when (eq? (car (entry-key e)) 'function)) (entry-id e))))

(define changes #f)
(define (registry-signal)
  (unless changes
    (define generation (registry-generation (current-registry)))
    (define new (signal generation))
    (set! changes new)
    (void (thread (lambda ()
                    (let loop ([seen generation])
                      (define now (registry-generation (sync (registry-evt seen))))
                      (signal-post! new now)
                      (loop now))))))
  changes)
