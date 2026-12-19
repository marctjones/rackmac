#lang racket/base
;; The session-and-file-changes extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads session-and-file-changes.
(require "session.rkt"
         "external-change.rkt"
         "compare.rkt"
         "ui/change-banner.rkt")
(module load-order racket/base (provide priority) (define priority 20))
