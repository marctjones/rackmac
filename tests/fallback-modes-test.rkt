#lang racket/base
;; Two extensions that open a tab in another extension's Language fall back to plain text when that one is left out,
;; as recovery does (a Comments review and the Scratch Pad are never lost for want of Markdown or Code languages).
;; Under RACKMAC_TEST new-buffer! raises for an unregistered mode, so these also pin that the callers name a known one.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base
         "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt" "../rackmac/mode.rkt"
         "../rackmac/annotations.rkt" "../rackmac/settings.rkt"
         "../rackmac/ext/comments/annotation-panel.rkt" "../rackmac/ext/text-tools/tools-menu.rkt"
         (only-in "../rackmac/buffer-api.rkt" replace-range! buffer-length buffer-substring))

(check-true (and (getenv "RACKMAC_TEST") #t) "the guard is on")
(check-false (find-mode 'markdown-mode) "Markdown is left out of this test")
(check-false (find-mode 'racket-mode) "Code languages is left out of this test")
(setting-set! 'author-name "Pat Lee")
(define f (make-main-frame))
(define (text-of b) (buffer-substring 0 (buffer-length b) b))

(test-case "Save Review as Note, Markdown out: the review opens as a plain-text note, text intact"
  (define u (new-buffer! "Draft"))
  (set-current-buffer! u)
  (replace-range! 0 0 "Untitled words." u)
  (new-comment! u 0 9 "A comment")
  (define r (save-review-as-note! u))
  (check-eq? (send r get-mode) 'text-mode)
  (check-regexp-match #rx"^# Review of Draft" (text-of r))
  (check-regexp-match #rx"A comment" (text-of r)))

(test-case "Scratch Pad, Code languages out: a plain-text tab holding the starter comment, unmodified"
  (run-command 'open-scratch-pad)
  (define b (current-buffer))
  (check-equal? (send b get-name) "Scratch Pad")
  (check-eq? (send b get-mode) 'text-mode)
  (check-regexp-match #rx"^;; Scratch Pad: a place to try Racket code" (text-of b))
  (check-false (send b is-modified?)))
