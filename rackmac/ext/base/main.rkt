#lang racket/base
;; The base extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads base.
(require "commands.rkt"
         "toolbar-defaults.rkt"
         "status-defaults.rkt"
         "context-defaults.rkt"
         "shortcuts-file.rkt"
         "toolbar-file.rkt"
         "projection-commands.rkt"
         "read-only-status.rkt")
(module load-order racket/base (provide priority) (define priority 10))
