#lang racket/base
;; Hooks: named moments that are not commits (docs/KERNEL.md §4.6).
(require racket/contract/base "private/hook.rkt")

(provide
 define-hook
 (contract-out
  [struct hook-spec ([name symbol?] [arguments (listof (cons/c symbol? contract?))] [doc string?]) #:omit-constructor]
  [add-hook! (->* (symbol? procedure?) (#:declared-by (or/c #f symbol?) #:doc (or/c #f string?)) void?)]
  [run-hook (->* (symbol?) #:rest list? void?)]))
