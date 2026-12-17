#lang racket/base
;; YAML front matter folded to one line in the Formatted view (#408, rackmac/md-front-matter.rkt):
;; a note opens with the block closed as "▸ title · tags"; a click opens it (the block is text, its
;; first "---" a snip) and closes it again, re-summarizing from the edited text; the snips' text is
;; the source, so save, copy, search and export see the whole block; the Source view always shows it.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/class racket/gui/base racket/file racket/list racket/string
         "ui-harness.rkt"
         "../rackmac/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/theme.rkt" "../rackmac/md-view.rkt"
         "../rackmac/md-style.rkt" "../rackmac/md-fold.rkt" "../rackmac/md-front-matter.rkt"
         "../rackmac/hook.rkt" "../rackmac/search.rkt")

;; Markdown on text% (the setting text-engine-markdown off), whatever the default: this tests
;; text%'s front-matter snip. The engine's front-matter block: tests/text-engine-f2-folds-test.rkt.
(require (only-in "../rackmac/lang-markdown-engine.rkt")      ; registers the setting
         (only-in "../rackmac/settings.rkt" [setting-set! pin-setting-set!]))
(pin-setting-set! 'text-engine-markdown #f #:save? #f)

(define f (make-main-frame))

(define fm "---\ntitle: My Note\ntags: [alpha, beta]\nauthor: Someone Else\n---")
(define source (string-append fm "\n# Heading\n\nBody with needle.\n"))

(define (note [text source] #:view [view 'formatted])
  (define b (new-buffer! "fm.md" #:mode 'markdown-mode))
  (send b insert text)
  (set-markdown-view! b view)
  (send b clear-undos)
  (send b set-modified #f)
  (send b set-position 0)
  (set-current-buffer! b)
  (define fr (new frame% [label "fm"] [width 700] [height 500]))
  (new editor-canvas% [parent fr] [editor b])
  (send fr reflow-container)
  b)

(define (snip b) (front-matter-snip-at b))

(test-case "the summary is title · tags"
  (check-equal? (front-matter-summary '(("title" . "My Note") ("tags" "a" "b"))) "My Note · a, b")
  (check-equal? (front-matter-summary '(("title" . "Only"))) "Only")
  (check-equal? (front-matter-summary '(("tags" "x"))) "x")
  (check-equal? (front-matter-summary '(("author" . "Me"))) "Front matter"))

(test-case "a note with front matter opens with the one-line summary"
  (define b (note))
  (define s (snip b))
  (check-true (and s #t))
  (check-equal? (send s get-state) 'closed)
  (check-equal? (send s get-label) "▸ My Note · alpha, beta")
  (check-equal? (send s get-count) (string-length fm))
  (check-equal? (send s get-source) fm "the hidden source")
  (check-equal? (send b document-text) source)
  (check-equal? (send b last-position) (string-length source))
  (check-false (send b is-modified?))
  (check-false (send b can-do-edit-operation? 'undo)))

(test-case "round trip: save, copy, search and export see the whole block"
  (define b (note))
  (define p (make-temporary-file "rackmac-fm-~a.md"))
  (send b save-to! p)
  (check-equal? (file->bytes p) (string->bytes/utf-8 source))
  (delete-file p)
  (send b set-position 0 (send b last-position))
  (send b copy)
  (check-equal? (send the-clipboard get-clipboard-string 0) source)
  (check-equal? (find-matches (send b document-text #:keep-positions? #t) "Someone")
                (list (let ([m (regexp-match-positions #rx"Someone" source)]) (car m))))
  (check-equal? (send b document-text 0 (string-length fm)) fm))

(test-case "the disclosure opens and closes the block"
  (define b (note))
  (send (snip b) click b)
  (check-equal? (send (snip b) get-state) 'open)
  (check-equal? (send (snip b) get-count) 3 "only the first --- is a snip")
  (check-equal? (send b get-text 3 (string-length fm)) (substring fm 3) "the rest is ordinary text")
  (check-equal? (send b document-text) source)
  (send (snip b) click b)
  (check-equal? (send (snip b) get-state) 'closed)
  (check-equal? (send (snip b) get-label) "▸ My Note · alpha, beta")
  (check-equal? (send b document-text) source)
  (check-false (send b is-modified?) "opening and closing are not edits"))

(test-case "editing inside the opened block restyles and re-summarizes it"
  (define b (note))
  (send (snip b) click b)
  (define at (cdr (car (regexp-match-positions #rx"My Note" source))))
  (send b insert " Two" at)
  (check-equal? (send (snip b) get-state) 'open "still open while editing")
  (send (snip b) click b)
  (check-equal? (send (snip b) get-label) "▸ My Note Two · alpha, beta")
  (check-equal? (send b document-text) (string-replace source "My Note" "My Note Two")))

(test-case "find reveals a closed block by opening it"
  (define b (note))
  (define m (car (regexp-match-positions #rx"Someone" source)))
  (run-hook 'reveal-range b (car m) (cdr m))
  (check-equal? (send (snip b) get-state) 'open)
  (check-equal? (send b get-text (car m) (cdr m)) "Someone"))

(test-case "a block being typed stays open under the caret; breaking its fences makes it text"
  (define b (note "# Title\n"))
  (check-false (snip b))
  (send b insert "---\ntitle: Fresh\n---" 0)
  (send b set-position 20)
  (check-false (snip b) "the caret is in the block: it stays text")
  (define c (note))
  (send (snip c) click c)
  (send c delete (- (string-length fm) 3) (string-length fm))   ; the closing fence
  (check-false (snip c) "no block, no snip")
  (check-equal? (send c get-text) (string-append (substring fm 0 (- (string-length fm) 3)) (substring source (string-length fm)))))

(test-case "the Source view always shows the block"
  (define b (note))
  (set-markdown-view! b 'source)
  (check-false (snip b))
  (check-equal? (send b get-text) source)
  (set-markdown-view! b 'formatted)
  (check-true (and (snip b) #t) "back to Formatted: closed again")
  (define s (note #:view 'source))
  (check-false (snip s)))

(test-case "a note without front matter, and one whose first block is not front matter, has no snip"
  (check-false (snip (note "# Just a heading\n\nBody\n")))
  (check-false (snip (note "text\n---\ntitle: x\n---\n"))))

(test-case "folds of sections and front matter coexist"
  (define b (note))
  (send b set-position (car (car (regexp-match-positions #rx"Body" source))))
  (run-command 'collapse-section)
  (check-equal? (length (fold-snips b)) 2)
  (check-equal? (send b document-text) source)
  (send (snip b) click b)
  (check-equal? (length (fold-snips b)) 2 "the front matter's open head and the section")
  (check-equal? (send b document-text) source))
