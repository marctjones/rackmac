#lang racket/base
;; Promote/Demote heading (⌘[ / ⌘]) and Move Section Up/Down (⌥↑ / ⌥↓) (#299, docs/UI-DESIGN.md
;; "Promote / Demote heading", "Move Section Up / Down"; docs/REPLAN.md E17.M2 outline-structure):
;; each is one undo step and falls through to the plain Outdent/Indent Lines and Move Line Up/Down
;; elsewhere, the same way md-lists.rkt's Enter/Tab/Shift-Tab fall through outside a list item.
;; Driven through the real registry and real (hidden) keymaps, plus direct unit tests of
;; md-outline.rkt's pure sibling/subtree model.
;; Notes are driven through the editor-neutral API (rackmac/buffer-api.rkt) and the tab's document
;; (the text engine's document).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require "mod-key.rkt")   ; the host's Mod key for faked shortcuts
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Language, so a Racket tab is one
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class racket/gui/base racket/file
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/buffer.rkt" "../rackmac/platform.rkt"
         "../rackmac/ext/markdown/outline-structure.rkt" "../rackmac/ext/markdown/md-outline.rkt"
         "../rackmac-markdown/main.rkt"
         (only-in "../rackmac/buffer-api.rkt" buffer-length buffer-substring set-buffer-selection!
                  insert-text)
         (only-in "../rackmac/document-view.rkt" buffer-document))

(define f (make-main-frame))
(define dir (make-temporary-file "outline-structure-~a" 'directory))
(define (pump [n 3]) (for ([i n]) (sleep/yield 0.01)))

;; A note holding `text`, opened from a file as a person opens one: unmodified, nothing to undo.
(define counter 0)
(define (note text)
  (set! counter (add1 counter))
  (define p (build-path dir (format "outline-~a.md" counter)))
  (call-with-output-file p (lambda (o) (write-string text o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (doc b) (buffer-document b))          ; the tab's engine document
(define (pos! b s [e s]) (set-buffer-selection! s e b))
(define (undo! b) (send (doc b) undo))
(define (can-undo? b) (send (doc b) can-do-edit-operation? 'undo))
(define (modified? b) (send (doc b) is-modified?))

;; ---- md-outline.rkt: the pure heading model (no buffer, no GUI) -------------------------------

(test-case "document-outline, siblings and subtree spans"
  (define full "# A\n## A1\n## A2\n# B\n## B1\n")
  (define doc (parse-document full))
  (define outline (document-outline doc))
  (check-equal? (map outline-heading-level outline) '(1 2 2 1 2))
  (define-values (A A1 A2 B B1) (apply values outline))
  (check-eq? (previous-sibling outline A2) A1)
  (check-false (previous-sibling outline A1) "A1 is A's first child, not a sibling of A")
  (check-eq? (next-sibling outline A) B)
  (check-false (next-sibling outline A2) "A2 is A's last child: nothing to move past")
  (define doc-end (string-length full))
  (check-equal? (heading-subtree-end outline A doc-end) (outline-heading-start B)
                "A's subtree includes its children, up to the next top-level heading")
  (check-equal? (heading-subtree-end outline A2 doc-end) (outline-heading-start B))
  (check-equal? (heading-subtree-end outline B1 doc-end) doc-end "the last heading's subtree runs to the end"))

;; ---- Promote / Demote -----------------------------------------------------------------------

(test-case "Demote increases a heading's level; Promote decreases it; each is one undo step"
  (define b (note "# Title\nbody"))
  (pos! b 3)                  ; inside "Title"
  (run-command 'demote-heading)
  (check-equal? (text b) "## Title\nbody")
  (undo! b)
  (check-equal? (text b) "# Title\nbody")
  (check-false (can-undo? b) "one edit, one undo step")
  (run-command 'demote-heading)
  (run-command 'promote-heading)
  (check-equal? (text b) "# Title\nbody"))

(test-case "Demote on a setext heading (multiple edits: an insert and an underline removal) is one undo step"
  (define b (note "Title\n-----\nbody"))    ; a setext H2
  (pos! b 2)
  (run-command 'demote-heading)             ; H2 -> H3: setext has no level 3, so it becomes ATX
  (check-equal? (text b) "### Title\nbody")
  (undo! b)
  (check-equal? (text b) "Title\n-----\nbody" "one undo step reverts both the insert and the removed underline")
  (check-false (can-undo? b)))

(test-case "Promote at H1 is a no-op (nothing higher than a level 1 heading)"
  (define b (note "# Title"))
  (run-command 'promote-heading)
  (check-equal? (text b) "# Title")
  (check-false (modified? b) "no edit at all -- not even an undo step"))

(test-case "Demote at H6 is a no-op (nothing lower than a level 6 heading)"
  (define b (note "###### Title"))
  (run-command 'demote-heading)
  (check-equal? (text b) "###### Title")
  (check-false (modified? b)))

(test-case "a selection spanning several headings demotes/promotes every one, as one undo step"
  (define b (note "## A\n### B\ntext"))
  (pos! b 0 (buffer-length b))
  (run-command 'demote-heading)
  (check-equal? (text b) "### A\n#### B\ntext")
  (undo! b)
  (check-equal? (text b) "## A\n### B\ntext" "one undo step for both headings")
  (check-false (can-undo? b) "one edit list, one undo step"))

(test-case "a selection spanning headings clamps only the ones already at the boundary"
  (define b (note "# A\n###### B\ntext"))
  (pos! b 0 (buffer-length b))
  (run-command 'demote-heading)
  (check-equal? (text b) "## A\n###### B\ntext" "A demotes; B (already H6) is left alone"))

(test-case "Promote/Demote off a heading line fall through to Outdent/Indent Lines"
  (define b (note "  plain"))
  (pos! b 2)
  (run-command 'promote-heading)
  (check-equal? (text b) "plain")
  (run-command 'demote-heading)
  (check-equal? (text b) "  plain"))

(test-case "outside Markdown, Promote/Demote fall through unchanged"
  (check-not-false (find-mode 'racket-mode) "racket-mode is registered: its Language is required above")
  (define b (new-buffer! "t.rkt" #:mode 'racket-mode))
  (insert-text "  (+ 1 2)" b)
  (set-current-buffer! b)
  (pos! b 2)
  (run-command 'promote-heading)
  (check-equal? (text b) "(+ 1 2)"))

;; ---- Move Section Up / Down -------------------------------------------------------------------

(test-case "Move Section Down moves a heading, with its subtree, past the next sibling"
  (define b (note "# A\n## A1\ntext\n# B\nmore\n"))
  (pos! b 2)                  ; on "# A"'s own line
  (run-command 'move-section-down)
  (check-equal? (text b) "# B\nmore\n# A\n## A1\ntext\n" "the child heading A1 moved as part of A")
  (undo! b)
  (check-equal? (text b) "# A\n## A1\ntext\n# B\nmore\n" "one undo step")
  (check-false (can-undo? b) "one edit, one undo step"))

(test-case "Move Section Up moves a heading, with its subtree, past the previous sibling, as one undo step"
  (define b (note "# A\ntext\n# B\n## B1\nmore\n"))
  (pos! b (+ (string-length "# A\ntext\n") 2))    ; on "# B"'s own line
  (run-command 'move-section-up)
  (check-equal? (text b) "# B\n## B1\nmore\n# A\ntext\n" "the child heading B1 moved as part of B")
  (undo! b)
  (check-equal? (text b) "# A\ntext\n# B\n## B1\nmore\n")
  (check-false (can-undo? b) "one edit, one undo step"))

(test-case "Move Section Down gives the moved-in section its own line when the document had no final newline"
  (define b (note "# A\ntext\n# B\nmore"))                     ; no trailing newline
  (pos! b 2)                                     ; on "# A"'s own line
  (run-command 'move-section-down)
  (check-equal? (text b) "# B\nmore\n# A\ntext\n" "B does not run into A's text"))

(test-case "Move Section Up gives the moved-in section its own line when the document had no final newline"
  (define b (note "# A\ntext\n# B\nmore"))                     ; no trailing newline
  (pos! b (+ (string-length "# A\ntext\n") 2))    ; on "# B"'s own line
  (run-command 'move-section-up)
  (check-equal? (text b) "# B\nmore\n# A\ntext\n" "B does not run into A's text"))

(test-case "Move Section Up at the top of the document is a no-op"
  (define b (note "# A\ntext\n# B\nmore\n"))
  (pos! b 1)
  (run-command 'move-section-up)
  (check-equal? (text b) "# A\ntext\n# B\nmore\n")
  (check-false (modified? b)))

(test-case "Move Section Down at the bottom of the document is a no-op"
  (define b (note "# A\ntext\n# B\nmore\n"))
  (pos! b (+ (string-length "# A\ntext\n") 1))
  (run-command 'move-section-down)
  (check-equal? (text b) "# A\ntext\n# B\nmore\n")
  (check-false (modified? b)))

(test-case "Move Section Up on a section's first child is a no-op (no sibling in its own section)"
  (define b (note "# A\n## A1\n# B\n## B1\nend\n"))
  (pos! b (+ (string-length "# A\n## A1\n# B\n") 1))    ; on "## B1"
  (run-command 'move-section-up)
  (check-equal? (text b) "# A\n## A1\n# B\n## B1\nend\n")
  (check-false (modified? b)))

(test-case "Move Section Up/Down off a heading line fall through to Move Line"
  (define b (note "one\ntwo\nthree"))
  (pos! b 5)                  ; inside "two"; no headings anywhere
  (run-command 'move-section-down)
  (check-equal? (text b) "one\nthree\ntwo")
  (run-command 'move-section-up)
  (check-equal? (text b) "one\ntwo\nthree"))

(test-case "outside Markdown, Move Section falls through unchanged"
  (check-not-false (find-mode 'racket-mode) "racket-mode is registered: its Language is required above")
  (define b (new-buffer! "t2.rkt" #:mode 'racket-mode))
  (insert-text "one\ntwo" b)
  (set-current-buffer! b)
  (pos! b 1)
  (run-command 'move-section-down)
  (check-equal? (text b) "two\none"))

;; ---- key dispatch through markdown-mode's own keymap -------------------------------------------

(define (kev code #:cmd [cmd #f] #:alt [alt #f])
  (new key-event% [key-code code] [meta-down (mod-meta? cmd)] [control-down (mod-control? cmd)] [alt-down alt]))
;; A key as a person presses it: to the engine's view (which hands shortcuts to the tab's keymaps
;; once the key's callback returns, so pump).
(define (key! b ev)
  (send (send (doc b) current-view) on-char ev)
  (pump))

(test-case "⌘[/⌘] and ⌥↑/⌥↓ dispatch through markdown-mode's own keymap, ahead of the global one"
  (parameterize ([current-platform 'mac])
    (define b (note "## Title\ntext"))
    (pos! b 3)
    (key! b (kev #\] #:cmd #t))
    (check-equal? (text b) "### Title\ntext" "⌘] demotes")
    (key! b (kev #\[ #:cmd #t))
    (check-equal? (text b) "## Title\ntext" "⌘[ promotes")
    (define b2 (note "# A\ntext\n# B\nmore\n"))
    (pos! b2 2)
    (key! b2 (kev 'down #:alt #t))
    (check-equal? (text b2) "# B\nmore\n# A\ntext\n" "⌥↓ moves the section down")))
