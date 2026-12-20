#lang racket/base
;; Built-in modes. Every one uses the same public define-mode that user code gets.
;; The Languages that hold a codec are defined with it, in the text engine's modules (wave 3, R):
;; text-mode, the root, in lang-plain-text.rkt; markdown-mode in lang-markdown-engine.rkt; prog-mode,
;; the parent of the code Languages, and racket-mode, in lang-code-engine.rkt (Code languages).
;; Here: prog-mode's keys (Markdown binds its own: hardening item 11).
(require "mode.rkt" "keymap.rkt")
(provide code-keymap)

;; run-code-only (#288): Run Selection/Run Document (rackmac/commands.rkt, bound here via
;; #:key-keymap) live only for prog-mode and its children -- ⌘Return does nothing in a note
;; because it is simply unbound there, not merely disabled. prog-mode's keymap.
(define code-keymap (make-keymap 'code))
