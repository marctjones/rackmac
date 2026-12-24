#lang racket/base
;; Scopes: where a registry entry applies (docs/KERNEL.md §8.1).
(require racket/path)
(provide (struct-out scope) scope-levels everywhere in-region in-document in-mode in-kind in-folder)

;; level: one of scope-levels. value: what it names (a region, a document's number, a mode, a kind, a folder), or #f for everywhere.
;; kind: a document kind the scope is also limited to, or #f.
(struct scope (level value kind) #:transparent)
(define scope-levels '(region document mode kind folder everywhere))

(define everywhere (scope 'everywhere #f #f))
(define (in-region name #:kind [kind #f]) (scope 'region name kind))
(define (in-document ref) (scope 'document ref #f))
(define (in-mode name #:kind [kind #f]) (scope 'mode name kind))
(define (in-kind name) (scope 'kind name #f))
(define (in-folder folder #:kind [kind #f])
  (scope 'folder (path->directory-path (simple-form-path folder)) kind))
