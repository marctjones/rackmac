#lang racket/base
;; What a described view gives to be dragged, for views.rkt. In a module of its own, since views.rkt passes on all that it has of
;; Rally's vocabulary, and Rally's own drag-description takes files.
(require (only-in "../rally/rally/describe.rkt" drag-description) "passed.rkt")
(provide-through without-files drag-description)
