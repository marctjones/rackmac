#lang racket/base
;; Changing a tab's Language between two of the engine's (Plain Text, Markdown, a code Language), from
;; the Language menu or by Save As under another kind of name: the tab keeps ONE engine document, its
;; kind re-pointed (engine-document%'s set-kind!), so Undo reaches the edits made before the change,
;; the selection, the view (its scroll, a split's panes), Find's matches and the comments stay, and the
;; view's styling, face and wrapping follow the new Language.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/file
         "../rackmac/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt"
         "../rackmac/annotations.rkt" "../rackmac/settings.rkt"
         "../rackmac/modes.rkt" "../rackmac/md-view.rkt"
         "../rackmac/lang-plain-text.rkt" (only-in "../rackmac/lang-code-engine.rkt" code-engine-mode-of)
         (only-in "../rackmac/lang-markdown-engine.rkt" markdown-engine-mode-name)
         (only-in "../rackmac/theme.rkt" prose-face mono-face)
         (only-in "../rackmac/text-engine/code-colors.rkt" state-has-code-colors?)
         (only-in "../rackmac/text-engine/layout.rkt" state-folds)
         (only-in "../rackmac-text/main.rkt" state-decorations)
         "../rackmac/text-engine/document.rkt")

(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "lang-switch-~a" 'directory))
(define racket-engine (code-engine-mode-of 'racket-mode))
(define (fresh mode text)
  (define b (new-buffer! "switch" #:mode mode #:text text))
  (set-current-buffer! b)
  (pump)
  b)
(define (doc-of b) (engine-document-of b))
(define (text-of b) (send (doc-of b) document-text))
(define (kind-of b) (get-field kind (doc-of b)))
(define (face-of b) (send (send (send (doc-of b) current-view) get-font) get-face))
(define (type-at! b pos str) (send (doc-of b) insert str pos pos))
;; Each type-at! is its own undo step: the history joins typing within 500 ms, so the clock is moved on.
(define (step!) (sleep 0.6))

(define (switch-keeps-undo from to text want-kind)
  (define b (fresh from text))
  (define d (doc-of b))
  (define v (send d current-view))
  (type-at! b 0 "One. ")
  (step!)
  (send d set-position 2 4)
  (send b set-mode! to)
  (pump)
  (check-eq? (doc-of b) d "the same document")
  (check-eq? (send (doc-of b) current-view) v "the same view, so the scroll stays")
  (check-eq? (kind-of b) want-kind "the document's kind follows the Language")
  (check-equal? (send d text-selection) (cons 2 4) "the selection stays")
  (check-true (send b is-modified?))
  (send d undo)
  (pump)
  (check-equal? (text-of b) text "Undo takes back the edit made before the change")
  (check-false (send b is-modified?) "back at the step the tab opened with")
  (send d redo)
  (check-equal? (text-of b) (string-append "One. " text))
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "Plain Text to Markdown keeps the document, its undo and its selection"
  (switch-keeps-undo plain-text-engine-mode-name markdown-engine-mode-name "# Head\nbody\n" 'markdown))

(test-case "Markdown to Plain Text keeps the document, its undo and its selection"
  (switch-keeps-undo markdown-engine-mode-name plain-text-engine-mode-name "# Head\nbody\n" 'plain-text))

(test-case "a code Language to Plain Text keeps undo, and sets the prose face again"
  (switch-keeps-undo racket-engine plain-text-engine-mode-name "(define x 1)\n" 'plain-text)
  (define b (fresh racket-engine "(define x 1)\n"))
  (check-equal? (face-of b) mono-face)
  (send b set-mode! plain-text-engine-mode-name)
  (pump)
  (check-equal? (face-of b) prose-face)
  (check-false (state-has-code-colors? (send (doc-of b) get-state)) "no coloring field left")
  (kill-buffer! b))

(test-case "Plain Text to a code Language keeps undo, sets the code face and colors"
  (switch-keeps-undo plain-text-engine-mode-name racket-engine "(define x 1)\n" 'code)
  (define b (fresh plain-text-engine-mode-name "(define x 1)\n"))
  (send b set-mode! racket-engine)
  (pump)
  (check-equal? (face-of b) mono-face)
  (check-true (state-has-code-colors? (send (doc-of b) get-state)))
  (kill-buffer! b))

(test-case "the old name chosen from the Language menu (markdown-mode) keeps undo too"
  (switch-keeps-undo plain-text-engine-mode-name 'markdown-mode "# Head\nbody\n" 'markdown))

(test-case "Save As under a .md name keeps undo: one Undo takes back the edit typed before"
  (define p (build-path dir "plain.txt"))
  (display-to-file "# Heading\nbody\n" p #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (define d (doc-of b))
  (send d set-position 14)
  (send d insert " more")
  (define p2 (build-path dir "plain.md"))
  (parameterize ([choose-save-path (lambda (b dir) p2)]) (run-command 'save-as))
  (pump)
  (check-eq? (send b get-mode) markdown-engine-mode-name)
  (check-eq? (doc-of b) d "the same document")
  (check-eq? (kind-of b) 'markdown)
  (check-false (send b is-modified?) "saved")
  (send d undo)
  (check-equal? (text-of b) "# Heading\nbody\n")
  (check-true (send b is-modified?) "undone past the save: modified again")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "a comment stays on its words across the change, and follows edits made after it"
  (define b (fresh plain-text-engine-mode-name "The quick brown fox.\n"))
  (define a (new-comment! b 4 9 "Is it quick?"))
  (send b set-mode! markdown-engine-mode-name)
  (pump)
  (type-at! b 0 "Oh, ")
  (define a2 (find-annotation b (annotation-id a)))
  (check-equal? (annotation-quote b a2) "quick" "carried through the edit after the change")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "Find's matches stay"
  (define b (fresh plain-text-engine-mode-name "cat dog cat\n"))
  (define d (doc-of b))
  (send d set-find-marks! (list (cons 0 3) (cons 8 11)))
  (send b set-mode! markdown-engine-mode-name)
  (pump)
  (check-equal? (send (doc-of b) find-mark-ranges) (list (cons 0 3) (cons 8 11)))
  (kill-buffer! b))

(test-case "a split Markdown tab changed to Plain Text: both panes still draw"
  (define b (fresh markdown-engine-mode-name "# Head\n*body*\n"))
  (define d (doc-of b))
  (define holder (new frame% [label "split"] [width 400] [height 300]))
  (define v2 (send d make-view holder))      ; a second pane, inactive
  (pump)
  (send b set-mode! plain-text-engine-mode-name)
  (pump)
  (check-eq? (kind-of b) 'plain-text)
  (check-not-exn (lambda () (send v2 get-view-state) (send v2 current-layout)))
  (check-not-exn (lambda () (send (send d current-view) current-layout)))
  (send d release-one-view! v2)
  (kill-buffer! b))

(test-case "a closed front matter does not stay hidden once the note is Plain Text"
  (define p (build-path dir "fm.md"))
  (display-to-file "---\ntitle: Memo\n---\n# Head\nbody\n" p #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (define d (doc-of b))
  (check-not-false (assq 'md-folds (state-decorations (send d get-state))) "Markdown folds it")
  (send b set-mode! plain-text-engine-mode-name)
  (pump)
  (define s (send d get-state))
  (check-false (assq 'md-folds (state-decorations s)) "Markdown's folds go with Markdown")
  (check-equal? (vector-length (state-folds s)) 0 "nothing else hides the text")
  (kill-buffer! b))
