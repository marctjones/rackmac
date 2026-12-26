#lang racket/base
;; racket/set for parts, without what brings code along in a value: a set with its maker's own equality, a struct that
;; answers as a set, a set behind an impersonator. Whoever used such a value would run the part's code (REDESIGN.md §16).
(require racket/set)
(provide (except-out (all-from-out racket/set)
                     gen:set define-custom-set-types make-custom-set-types make-custom-set make-weak-custom-set
                     make-mutable-custom-set impersonate-hash-set chaperone-hash-set set/c set-implements/c))
