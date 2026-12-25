#lang racket/base
;; How `derive-again!`, which entries.rkt offers to parts, reaches derived.rkt, which does it: entries.rkt can require neither that nor Rally.
(provide derive-again! on-derive-again!)

(define listener (box void))
(define (on-derive-again! proc) (set-box! listener proc))
(define (derive-again! name) (void ((unbox listener) name)))
