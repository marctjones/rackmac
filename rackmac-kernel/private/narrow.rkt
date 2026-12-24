#lang racket/base
;; What a part sees of the open documents (docs/REDESIGN.md §3.4, #919). Every argument on its way into a part passes here
;; (invoker.rkt), so a part that was not given (documents read) gets the one document its command was run on, whoever calls
;; it and with what.
(require racket/treelist "ambient.rkt" "context.rkt" "grant.rkt" "kstate.rkt" "value.rkt")
(provide narrow)

(define (narrow v o)
  (cond
    [(holds? o '(documents read)) (if (invocation? v) (struct-copy invocation v [by o]) v)]
    [(context? v) (narrow-context v)]
    ;; It becomes the part's own to ask: else a hook could give the person's back as its follow-up.
    [(invocation? v) (struct-copy invocation v [context (narrow-context (invocation-context v))] [by o])]
    [(run? v) (struct-copy run v [invocation (narrow (run-invocation v) o)])]
    [(workspace? v) (only-document v (let ([r (current-run)]) (and r (active-run-document r))))]
    [else v]))

;; The scope chain keeps the whole workspace, which looking up a setting needs. A part has no name that opens a chain.
(define (narrow-context c)
  (struct-copy context c [workspace (only-document (context-workspace c) (context-document c))]))

;; The workspace with this document and its views only, or with none. Its messages, layout and history speak of others.
(define (only-document w ref)
  (define record (and ref (workspace-document w ref)))
  (define views (for/hash ([(id v) (in-hash (workspace-views w))] #:when (and record (equal? (view-state-ref v) ref))) (values id v)))
  (struct-copy workspace empty-workspace
               [documents (if record (hash ref record) (hash))]
               [order (if record (treelist ref) (treelist))]
               [views views]
               [focus (and (hash-has-key? views (workspace-focus w)) (workspace-focus w))]
               [version (workspace-version w)]
               [next (workspace-next w)]))
