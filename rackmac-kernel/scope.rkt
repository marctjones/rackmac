#lang racket/base
;; Scope: where an entry applies, and the one rule that finds it (docs/KERNEL.md §8), with settings, keys and modes.
(require racket/contract/base
         "private/key-chord.rkt" "private/kinds.rkt" "private/registry.rkt" "private/resolve.rkt"
         "private/scope.rkt" "private/settings.rkt" "private/value.rkt")

(define level/c (or/c 'region 'document 'mode 'kind 'folder 'everywhere))

(provide
 (contract-out
  [struct scope ([level level/c] [value any/c] [kind (or/c #f symbol?)]) #:omit-constructor]
  [everywhere scope?]
  [in-region (->* (symbol?) (#:kind (or/c #f symbol?)) scope?)]
  [in-document (-> document-number? scope?)]
  [in-mode (->* (symbol?) (#:kind (or/c #f symbol?)) scope?)]
  [in-kind (-> symbol? scope?)]
  [in-folder (->* (path-string?) (#:kind (or/c #f symbol?)) scope?)]
  [scope-chain? (-> any/c boolean?)]
  [rename make-scope-chain scope-chain (-> workspace? registry? (or/c #f view-id?) scope-chain?)]
  [root-scope-chain (-> workspace? registry? root? scope-chain?)]
  [scope-chain-levels (-> scope-chain? (listof scope?))]
  [kind-ancestors (-> symbol? registry? (listof symbol?))]
  [kind-is-a? (-> symbol? symbol? registry? boolean?)]
  [resolve (-> symbol? any/c scope-chain? (or/c #f entry?))]
  [resolve-all (-> symbol? any/c scope-chain? (listof entry?))]
  [resolve-every (-> symbol? scope-chain? (listof entry?))]
  [struct mode-spec ([name symbol?] [title string?] [doc string?] [applies-to (listof symbol?)])]
  [struct setting-spec ([name symbol?] [contract flat-contract?] [default any/c] [doc string?] [scopes (listof level/c)]) #:omit-constructor]
  [make-setting-spec (->* (symbol? flat-contract? any/c #:doc string?) (#:scopes (listof level/c)) setting-spec?)]
  [setting-ref (-> symbol? scope-chain? any/c)]
  [rename string->key-chord key-chord (-> string? key-chord?)]
  [key-chord? (-> any/c boolean?)]
  [key-chord->string (-> key-chord? string?)]
  [key-chord-modifiers (-> key-chord? (listof string?))]
  [key-chord-key (-> key-chord? string?)]))
