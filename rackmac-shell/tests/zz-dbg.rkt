#lang racket/base
(require "isolated.rkt" "support.rkt" "../window.rkt" "../shortcuts.rkt" "../palette.rkt")
(start-shell!) (void (open-shell!)) (turns)
(define r (time (shortcut-rows)))
(for ([c r]) (printf "~a | ~a | ~a | ~a\n" (named-command-title c) (named-command-keys c) (named-command-where c) (named-command-name c)))
