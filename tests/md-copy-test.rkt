#lang racket/base
;; Copy and Cut (#334, docs/UI-DESIGN.md §2.2.1; changed 2026-12-18): in Formatted the clipboard gets
;; what shows and Rackmac keeps the Markdown for Paste into a note; in Source it gets the source. A real
;; round trip through the system clipboard from the Edit commands, on a hidden window. The
;; clipboard holds plain text only (no styled editor data), so pasting into a code document gets
;; no heading sizes, and pasting into a note formats it there. The user's clipboard text is put
;; back afterwards. A note is driven through rackmac/api, so this runs on either editor.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/theme.rkt" "../rackmac/ext/markdown/md-view.rkt"
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt")
         (only-in "../rackmac/buffer-api.rkt" insert-text set-buffer-selection!)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text))

(define f (make-main-frame))                ; hidden: show is never called
(define saved (send the-clipboard get-clipboard-string 0))

(define source "# Minutes\n\nThe **board** met on `Tuesday`.\n")
(define (note #:view [view 'formatted])
  (define b (new-buffer! "copy.md" #:mode 'markdown-mode))
  (insert-text source b)
  (set-markdown-view! b view)
  (set-current-buffer! b)
  b)
(define (clip) (send the-clipboard get-clipboard-string 0))

(test-case "copy across a heading and a bold run: what shows in Formatted, the Markdown source in Source"
  (for ([view '(formatted source)])
    (define b (note #:view view))
    (define end (+ 5 (caar (regexp-match-positions #rx"board" source))))
    (set-buffer-selection! 2 end b)
    (run-command 'copy)
    (check-equal? (clip) (if (eq? view 'formatted) "Minutes\n\nThe board" (substring source 2 end)) (format "~a view" view))
    (check-equal? (buffer-text b) source "copy changes nothing")))

(test-case "the clipboard carries no styled editor data, only text"
  (note)
  (set-buffer-selection! 0 9)
  (run-command 'copy)
  (check-equal? (clip) "Minutes" "Formatted: what shows")
  (check-false (send the-clipboard get-clipboard-data "WXME" 0) "no styled snips to paste back"))

(test-case "cut takes the text out and puts what shows on the clipboard, as one undoable step"
  (define b (note #:view 'formatted))
  (set-buffer-selection! 11 (sub1 (string-length source)) b)
  (run-command 'cut)
  (check-equal? (clip) "The board met on Tuesday.")
  (check-equal? (buffer-text b) "# Minutes\n\n\n")
  (run-command 'undo)
  (check-equal? (buffer-text b) source))

(test-case "pasting into code gets the words; pasting into a note gets the Markdown, formatted there"
  (define b (note))
  (set-buffer-selection! 0 9 b)
  (run-command 'copy)
  (define code (new-buffer! "copy.rkt" #:mode 'racket-mode))
  (set-current-buffer! code)
  (run-command 'paste)
  (check-equal? (buffer-text code) "Minutes")
  (define other (new-buffer! "paste.md" #:mode 'markdown-mode))
  (set-current-buffer! other)
  (insert-text "Body text\n\n" other)
  (run-command 'paste)
  (check-equal? (buffer-text other) "Body text\n\n# Minutes"))

(send the-clipboard set-clipboard-string (or saved "") 0)
