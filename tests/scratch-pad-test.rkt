#lang racket/base
;; Tools > Scratch Pad, run as the command (2026-12-17): the tab is the engine's and shows its starter
;; comment, unmodified. Before the fix the comment was sent to the tab's own locked text% and lost, so
;; the Scratch Pad opened empty; the other Scratch Pad tests build the tab with new-buffer! #:text.
(require "isolated-home.rkt")   ; first: before any ../rackmac module reads a setting
(require rackunit racket/class racket/string
         "../rackmac/app.rkt"
         "builtins.rkt"   ; Scratch Pad is a built-in extension's command since its move
         (only-in "../rackmac/command.rkt" run-command)
         (only-in "../rackmac/editor.rkt" current-buffer kill-buffer!)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer?))

(test-case "the Scratch Pad command opens a Racket engine tab holding its starter comment, unmodified"
  (run-command 'open-scratch-pad)
  (define b (current-buffer))
  (check-equal? (send b get-name) "Scratch Pad")
  (check-true (text-engine-buffer? b))
  (check-true (string-prefix? (buffer-text b) ";; Scratch Pad: a place to try Racket code.\n"))
  (check-false (send b is-modified?))
  ;; run again: the same tab, not a second one
  (run-command 'open-scratch-pad)
  (check-eq? (current-buffer) b)
  (kill-buffer! b))
