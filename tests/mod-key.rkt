#lang racket/base
;; The host's Mod key, for tests that send a shortcut as a key event. Keymaps resolve "Mod" when a binding is
;; made, with the real platform (rackmac/keymap.rkt): Command on macOS (racket/gui reports it as meta-down),
;; Ctrl on Windows and Linux (control-down). A test that fakes Command with meta-down therefore matches
;; nothing on Linux, even under (current-platform 'mac). Build the event with these fields instead.
;; A helper, not a test (its empty test submodule is at the end).
(provide host-mac? mod-meta? mod-control?)

(define host-mac? (eq? (system-type 'os) 'macosx))
;; The key-event% fields for "Mod held" when `mod?` is true.
(define (mod-meta? mod?) (and mod? host-mac?))
(define (mod-control? mod?) (and mod? (not host-mac?)))

(module test racket/base)
