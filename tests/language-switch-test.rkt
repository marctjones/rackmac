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
         "../rackmac/lang-plain-text.rkt" (only-in "../rackmac/lang-code-engine.rkt" code-engine-mode-of code-colors-request!
                  code-colors-job-of code-colors-deliver!)
         (only-in "../rackmac/lang-markdown-engine.rkt" markdown-engine-mode-name)
         (only-in "../rackmac/theme.rkt" prose-face mono-face)
         (only-in "../rackmac/text-engine/code-colors.rkt" state-has-code-colors? state-code-in-flight)
         (only-in "../rackmac/text-engine/layout.rkt" state-folds lay-font lay-styles)
         (only-in "../rackmac-text/main.rkt" state-decorations editor-state-selection selection-main
                  sel-range-from sel-range-to)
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
  (define mode (send b get-mode))
  (define face (face-of b))
  (define decorated? (send v get-decorated?))
  (check-equal? decorated? (not (eq? want-kind 'plain-text)) "styled as the new Language's documents are")
  ;; an edit typed after the change is undone first, then the one before it
  (type-at! b 0 "Two. ")
  (send d undo)
  (check-equal? (text-of b) (string-append "One. " text) "Undo takes back the edit made after the change")
  (send d undo)
  (pump)
  (check-equal? (text-of b) text "Undo takes back the edit made before the change")
  (check-false (send b is-modified?) "back at the step the tab opened with")
  ;; intended: Undo changes the text only, never the Language: the tab stays the new Language's
  (check-eq? (send b get-mode) mode "Undo does not change the Language back")
  (check-eq? (kind-of b) want-kind)
  (check-equal? (face-of b) face)
  (check-equal? (send v get-decorated?) decorated?)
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
  (check-equal? (file->bytes p2) #"# Heading\nbody more\n" "the bytes written")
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

(test-case "a split Markdown tab changed to Plain Text and back: the second pane keeps its own selection"
  (define b (fresh markdown-engine-mode-name "# Head\n*body* and *more*\n"))
  (define d (doc-of b))
  (define v1 (send d current-view))
  (send d set-position 9)                     ; inside "body"
  (define holder (new frame% [label "split"] [width 400] [height 300]))
  (define v2 (send d make-view holder))      ; a second pane, inactive, with the caret in "body"
  (pump)
  (send d set-position 20)                    ; the active pane's caret moves into "more"
  (define (sel-of v) (let ([m (selection-main (editor-state-selection (send v get-view-state)))])
                       (cons (sel-range-from m) (sel-range-to m))))
  (check-equal? (sel-of v2) (cons 9 9) "the second pane's own caret")
  (send b set-mode! plain-text-engine-mode-name)
  (pump)
  (check-eq? (kind-of b) 'plain-text)
  (check-false (send v2 get-decorated?) "the second pane is plain too")
  (check-false (send v1 get-decorated?))
  (check-not-exn (lambda () (send v2 current-layout) (send v1 current-layout)))
  (check-equal? (let ([m (selection-main (send v2 get-own-selection))]) (cons (sel-range-from m) (sel-range-to m)))
                (cons 9 9) "it keeps its own caret (Plain Text's panes draw the shared state with it)")
  (send b set-mode! markdown-engine-mode-name)
  (pump)
  (check-true (send v2 get-decorated?))
  (check-equal? (sel-of v2) (cons 9 9)
                "Markdown again: the pane draws its own caret's state (its inline markup), not the active pane's")
  (check-equal? (sel-of v1) (cons 20 20))
  (check-not-exn (lambda () (send v2 current-layout)))
  (send d release-one-view! v2)
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "a Language change ends the undo step: typing just before and just after it are two steps"
  (define b (fresh plain-text-engine-mode-name ""))
  (define d (doc-of b))
  (define v (send d current-view))
  (for ([c "ab"]) (send v handle-key! c))
  (send b set-mode! markdown-engine-mode-name)
  (for ([c "cd"]) (send v handle-key! c))     ; well within 500 ms of "ab"
  (check-equal? (text-of b) "abcd")
  (send d undo)
  (check-equal? (text-of b) "ab" "only the typing after the change is undone")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "Markdown to a code Language restyles the view: the code face, its layout made again"
  (define b (fresh markdown-engine-mode-name "# Head\nbody\n"))
  (define v (send (doc-of b) current-view))
  (define before (send v current-layout))
  (send b set-mode! racket-engine)
  (define after (send v current-layout))
  (check-false (eq? before after) "a new layout")
  (check-equal? (send (lay-font after) get-face) mono-face)
  (check-false (equal? (lay-styles before) (lay-styles after)) "Markdown's heading style is gone")
  (send b set-mode! markdown-engine-mode-name)
  (check-equal? (send (lay-font (send v current-layout)) get-face) prose-face)
  (kill-buffer! b))

(test-case "leaving a code Language drops its color job, and a batch arriving after is ignored"
  ;; not pumped before the request: the timer's own request would start (and maybe finish) a job first
  (define b (new-buffer! "code" #:mode racket-engine
                         #:text (apply string-append (for/list ([i 20000]) (format "(define x~a ~a)\n" i i)))))
  (define d (doc-of b))
  (check-not-false (code-colors-request! b))
  (define token (state-code-in-flight (send d get-state)))
  (check-not-false (code-colors-job-of d) "a job in flight")
  (send b set-mode! plain-text-engine-mode-name)
  (check-false (code-colors-job-of d) "dropped")
  (check-not-exn (lambda () (code-colors-deliver! d token #f '() #t)) "a late batch: nothing to color")
  (pump 20)
  (check-false (state-has-code-colors? (send d get-state)))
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

(test-case "a Language change inside an edit group leaves the group open: its edits stay one undo step"
  (define b (fresh plain-text-engine-mode-name "text\n"))
  (define d (doc-of b))
  (send d begin-edit-sequence)
  (send d insert "x" 0 0)
  (send b set-mode! markdown-engine-mode-name)
  (check-true (send d in-edit-group?) "the caller's group is still open")
  (send d insert "y" 1 1)
  (send d end-edit-sequence)
  (pump)
  (check-equal? (text-of b) "xytext\n")
  (check-eq? (kind-of b) 'markdown)
  (send d undo)
  (check-equal? (text-of b) "text\n" "the group's two edits are one step")
  (send b set-modified #f)
  (kill-buffer! b))
