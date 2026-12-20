#lang racket/base
;; Insert Date (#352): ISO dates at the caret with a fixed clock, replacing a selection, one
;; undo step, reachable from the Edit menu, the palette and Word's shortcut.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class racket/date "../rackmac/ext/templates/insert-date.rkt" "../rackmac/command.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/keymap.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring
                  set-buffer-selection!)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

;; 2026-09-30 14:05 local time.
(define fixed (find-seconds 0 5 14 30 9 2026))
;; A note opens in the text engine, so the test drives it through rackmac/api; Undo goes to its document.
(define (doc text [start 0] [end start])
  (define b (new-buffer! "dates" #:mode 'markdown-mode))
  (insert-text text b)
  (set-buffer-selection! start end b)
  (set-current-buffer! b) b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (undo! b) (send (engine-document-of b) undo))

(test-case "dates are ISO, zero-padded, from the clock"
  (check-equal? (date-string fixed) "2026-09-30")
  (check-equal? (date-time-string fixed) "2026-09-30 14:05")
  (check-equal? (date-string (find-seconds 0 0 9 3 1 2027)) "2027-01-03"))

(test-case "Insert Date types today's date at the caret"
  (define b (doc "Call on " 8))
  (parameterize ([current-clock (lambda () fixed)]) (run-command 'insert-date))
  (check-equal? (text b) "Call on 2026-09-30"))

(test-case "it replaces a selection, and one Undo takes it back"
  (define b (doc "Due DATE here" 4 8))
  (parameterize ([current-clock (lambda () fixed)]) (run-command 'insert-date-time))
  (check-equal? (text b) "Due 2026-09-30 14:05 here")
  (undo! b)
  (check-equal? (text b) "Due DATE here"))

(test-case "reachable: Edit menu, palette words, Word's shortcut"
  (define c (find-command 'insert-date))
  (check-equal? (command-menu c) "Edit")
  (check-not-false (member "today" (command-aliases c)))
  (check-not-false (command-shortcut 'insert-date)))
