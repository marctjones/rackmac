#lang racket/base
;; For the program that has the window: the libraries it offers to parts, and a part's code on the window's thread
;; (docs/ELEMENTS.md, docs/KERNEL.md §9.7).
(require racket/contract/base "private/ambient.rkt" "private/compartment.rkt" "private/grant.rkt" "private/invoker.rkt" "private/libraries.rkt" (only-in "private/part.rkt" every-name-for-parts file-that-defines names-for-parts))
(provide
 (contract-out
  [offer-library! (->* (symbol? path? namespace? #:identity string?) (#:needs (or/c #f known-request?)) void?)]
  [names-for-parts (-> (hash/c symbol? (listof symbol?) #:immutable #t))]
  [every-name-for-parts (-> (hash/c symbol? (listof symbol?) #:immutable #t))]     ; with those that Racket has too
  [file-that-defines (-> symbol? symbol? (or/c #f (cons/c path? symbol?)))]        ; a library's name: its file, and its name there
  [hand-over (-> any/c (-> procedure? any/c) any/c)]
  [handed-over? (-> any/c boolean?)]
  [handed-over-ended? (-> any/c boolean?)]
  [call-window (->* ((-> any)) (#:within (-> (-> any) any)) any)]
  [run-outside-in! (-> (-> (-> any) any) void?)]     ; what goes round the kernel's and the program's code while a part has called it
  [kernels-own (-> procedure? procedure?)]
  [parts-own (-> procedure? procedure?)]
  [call-view (-> procedure? any)]))
(define (handed-over? v) (in-place? v))
(define (handed-over-ended? v) (and (in-place? v) (in-place-ended? v)))
;; For what the program gives a part to call: it runs as the kernel, and not as the part that calls it.
(define (kernels-own proc) (own proc kernel-owner 'callback))
;; For what the running part gives in a value that the program keeps and that is not taken apart on its way: it runs as that part, whoever calls it, and may
;; take as long as presenting a value does.
(define (parts-own proc) (own proc (current-owner) 'data))
