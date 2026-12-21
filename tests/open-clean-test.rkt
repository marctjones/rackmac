#lang racket/base
;; A note that was only opened, never edited, is not "modified" (no • on its tab, no Save prompt
;; on quit), whatever restyling, spell checking or autosave did to it while it opened.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class  racket/file racket/list
         "../rackmac/app.rkt" "../rackmac/editor.rkt")

(void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-open-clean~a" 'directory))))
(define f (open-test-window!))                 ; hidden
(define dir (make-temporary-file "rackmac-open-clean-notes~a" 'directory))

(define sample "# Title\n\nCall with **Exhibit B** and `code`. Teh schedule.\n\n> quote\n\n- [x] done\n- [ ] open\n")
(for ([name '("plain.md" "with space — dash.md")])
  (test-case (format "opening ~a leaves it unmodified, also after the idle timers ran" name)
    (define p (build-path dir name))
    (display-to-file sample p #:exists 'truncate)
    (define b (open-file! p))
    (set-current-buffer! b)
    (check-false (send b is-modified?) "right after opening")
    (sleep 0.8) (pump!)                      ; let debounced restyle / spell / autosave timers fire
    (pump!)
    (check-false (send b is-modified?) "after the timers")))
