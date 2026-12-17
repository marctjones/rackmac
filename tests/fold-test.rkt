#lang racket/base
;; Collapse/Expand Section (#300, rackmac/md-fold.rkt): a folded section is one snip whose text is
;; the hidden source, so positions, save, copy, search and export see the whole note; the caret
;; never rests inside it; find reveals a fold a match is in; stale folds and the Source view put
;; the characters back. Keys go through the editor itself on an unshown canvas.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/class racket/gui/base racket/file racket/list racket/string
         "ui-harness.rkt"
         "../rackmac/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/theme.rkt" "../rackmac/md-view.rkt" "../rackmac/md-format.rkt"
         "../rackmac/md-style.rkt" "../rackmac/md-fold.rkt" "../rackmac/hook.rkt" "../rackmac/search.rkt"
         "../rackmac/doc-text.rkt")

;; Markdown on text% (the setting text-engine-markdown off), whatever the default: this tests
;; text%'s fold snips. The engine's section folds: tests/text-engine-f2-folds-test.rkt.
(require (only-in "../rackmac/lang-markdown-engine.rkt")      ; registers the setting
         (only-in "../rackmac/settings.rkt" [setting-set! pin-setting-set!]))
(pin-setting-set! 'text-engine-markdown #f #:save? #f)

(define f (make-main-frame))

(define source
  (string-append "# One\n\nFirst body line.\nSecond body line with needle.\n\n"
                 "## Child\n\nChild body.\n\n"
                 "# Two\n\nTwo body.\n"))

(define (note [text source] #:view [view 'formatted])
  (define b (new-buffer! "fold.md" #:mode 'markdown-mode))
  (send b insert text)
  (set-markdown-view! b view)
  (send b clear-undos)
  (send b set-modified #f)
  (send b set-position 0)
  (set-current-buffer! b)
  (define fr (new frame% [label "fold"] [width 700] [height 500]))
  (new editor-canvas% [parent fr] [editor b])
  (send fr reflow-container)
  b)

(define (key b code #:shift [shift #f])
  (send b on-char (new key-event% [key-code code] [shift-down shift])))
(define (inside-fold? b pos)
  (for/or ([f (in-list (fold-snips b))]) (< (car f) pos (+ (car f) (send (cdr f) get-count)))))
(define (at-text s) (car (regexp-match-positions (regexp-quote s) source)))

(test-case "Collapse Section hides the body in one snip whose text is the source"
  (define b (note))
  (send b set-position (car (at-text "First")))
  (run-command 'collapse-section)
  (define folds (fold-snips b))
  (check-equal? (length folds) 1)
  (define one-end (- (car (at-text "# Two")) 1))              ; the newline before the next heading stays
  (define hs (cdr (at-text "# One")))
  (check-equal? (car (car folds)) hs "right after the heading's text")
  (check-equal? (send (cdr (car folds)) get-count) (- one-end hs))
  (check-equal? (send (cdr (car folds)) get-source) (substring source hs one-end))
  (check-equal? (send b document-text) source "the document's text is unchanged")
  (check-equal? (send b last-position) (string-length source) "positions are source offsets")
  (check-false (send b is-modified?) "folding is not an edit")
  (check-false (send b can-do-edit-operation? 'undo) "and never enters undo")
  (check-equal? (send b get-start-position) hs "the caret was in the section: now at the heading's end"))

(test-case "round trip: save, copy, search and export see the hidden text"
  (define b (note))
  (send b set-position (car (at-text "First")))
  (run-command 'collapse-section)
  (define p (make-temporary-file "rackmac-fold-~a.md"))
  (send b save-to! p)
  (check-equal? (file->bytes p) (string->bytes/utf-8 source))
  (delete-file p)
  (send b set-position 0 (send b last-position))
  (send b copy)
  (check-equal? (send the-clipboard get-clipboard-string 0) source "copy")
  (define m (find-matches (send b document-text #:keep-positions? #t) "needle"))
  (check-equal? m (list (at-text "needle")) "search finds the hidden word at its source offset")
  (check-equal? (send b document-text 0 8) (substring source 0 8)))

(test-case "the caret never rests inside a fold"
  (define b (note))
  (run-command 'collapse-section)
  (for ([i (in-range (string-length source))])
    (key b 'right)
    (check-false (inside-fold? b (send b get-start-position)) (format "Right #~a" i)))
  (for ([p (in-range (send b last-position))])
    (send b set-position p)
    (check-false (inside-fold? b (send b get-start-position)) (format "set-position ~a" p))
    (send b set-position 0 p)
    (check-false (inside-fold? b (send b get-end-position)) (format "selection to ~a" p))))

(test-case "find reveals a fold a match is in"
  (define b (note))
  (send b set-position (car (at-text "First")))
  (run-command 'collapse-section)
  (define m (at-text "needle"))
  (run-hook 'reveal-range b (car m) (cdr m))
  (check-equal? (fold-snips b) '() "unfolded")
  (send b set-position (car m) (cdr m))
  (check-equal? (send b get-text (car m) (cdr m)) "needle" "the match is selectable text again")
  (check-equal? (send b document-text) source))

(test-case "Expand Section and a click on the snip put the characters back"
  (define b (note))
  (run-command 'collapse-section)
  (check-equal? (length (fold-snips b)) 1)
  (send b set-position 2)
  (run-command 'expand-section)
  (check-equal? (fold-snips b) '())
  (check-equal? (send b get-text) source)
  (run-command 'collapse-section)
  (send (cdr (car (fold-snips b))) click b)
  (check-equal? (fold-snips b) '())
  (check-equal? (send b get-text) source))

(test-case "folding a parent takes its folded child's text with it; expanding restores everything"
  (define b (note))
  (send b set-position (car (at-text "Child body")))
  (run-command 'collapse-section)
  (check-equal? (length (fold-snips b)) 1 "the child")
  (send b set-position 2)
  (run-command 'collapse-section)
  (check-equal? (length (fold-snips b)) 1 "one fold now: the parent's")
  (check-equal? (send b document-text) source)
  (run-command 'expand-section)
  (check-equal? (send b get-text) source))

(test-case "a fold whose heading is edited away goes back to text"
  (define b (note))
  (run-command 'collapse-section)
  (send b delete 0 2)                                           ; "# One" -> "One"
  (check-equal? (fold-snips b) '())
  (check-equal? (send b get-text) (substring source 2)))

(test-case "typing in the heading line keeps the fold"
  (define b (note))
  (run-command 'collapse-section)
  (send b set-position (cdr (at-text "# One")))
  (send b insert "s")
  (check-equal? (length (fold-snips b)) 1)
  (check-equal? (send b document-text) (string-replace source "# One" "# Ones")))

(test-case "the Source view shows everything; an empty section has nothing to fold"
  (define b (note))
  (run-command 'collapse-section)
  (set-markdown-view! b 'source)
  (check-equal? (fold-snips b) '())
  (check-equal? (send b get-text) source)
  (define c (note "# Empty\n# Next\n"))
  (send c set-position 2)
  (check-false (collapse-section! c))
  (define s (note #:view 'source))
  (check-false (collapse-section! s) "no folds in the Source view"))
