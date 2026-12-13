#lang racket/base
;; Required first by bench.rkt: its windows must not take keyboard focus (as every GUI test's,
;; tests/no-front.rkt), unless `front` is on the command line, for a run by a person who wants the
;; window in front at full size. With Stage Manager on, a window that is not in front is shown as
;; a thumbnail at the side; its drawing and flushing are the same, its compositing is not.
(require "../../rackmac/no-front.rkt")
(unless (member "front" (vector->list (current-command-line-arguments)))
  (void (enable-no-front!)))
