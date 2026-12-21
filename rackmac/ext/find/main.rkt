#lang racket/base
;; The find extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads find.
(require "find-highlight.rkt"
         "find-marks.rkt"
         "find-session.rkt"
         "find-bar-view.rkt"
         "find-bar.rkt")
;; For tools and tests that drive the bar through the loaded extension (extension-ref), never a
;; second, static instance: the bar, its session's count, and the view's parts.
(provide show-find-bar! hide-find-bar! set-find-options! main-find-bar
         find-bar-session find-bar-element find-bar-view-parts
         find-session-count find-session-count-role find-session-match-count
         find-session-replace-shown? find-session-advanced-shown?)
(module load-order racket/base (provide priority) (define priority 40))
