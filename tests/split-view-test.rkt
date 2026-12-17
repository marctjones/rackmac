#lang racket/base
;; View > Split (E2, docs/TEXT-ENGINE-DESIGN.md §5.1): one document shown twice in the real, hidden main
;; window. An edit in one pane appears in the other; each pane keeps its own caret, selection, scroll and
;; (Markdown) Formatted or Source; moving between panes adds no undo step, leaves the modified flag and
;; runs no 'text-changed; Undo is one history for the document and lands in the pane it is chosen in;
;; closing a pane leaves the other, active, with its own caret; what reads the current buffer reads the
;; focused pane's. A code tab's split starts no second colorer job; a Docling page is refused; a tab not on
;; the engine (--text%) cannot split. Panes are activated as focus and clicks do it (the view's on-focus
;; and on-event), never by a keystroke to the window.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/file racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/commands.rkt" "../rackmac/command.rkt"
         "../rackmac/settings.rkt" "../rackmac/hook.rkt" "../rackmac/md-view.rkt" "../rackmac/md-view-commands.rkt"
         "../rackmac/lang-docling.rkt"
         (only-in "../rackmac/buffer-api.rkt" buffer-selection-start buffer-selection-end insert-text
                  buffer-length buffer-substring)
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt"
         (only-in "../rackmac/text-engine/md-engine-view.rkt" engine-markdown-note engine-markdown-view)
         (only-in "../rackmac/text-engine/code-colors.rkt" state-has-code-colors? state-code-marks)
         "../rackmac-text/main.rkt")

(setting-set! 'text-engine-plain-text #t #:save? #f)   ; on under --text% too: plain text always splits
(setting-set! 'text-engine-markdown #t #:save? #f)
(define f (make-main-frame))                  ; hidden: show is never called
(send f reflow-container)
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "rackmac-split~a" 'directory))
(define (open! name text)
  (define p (build-path dir name))
  (display-to-file text p #:exists 'replace)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  b)
(define (run! name) (run-command/safe name) (send f reflow-container) (pump))
(define (enabled? name) (command-enabled? (find-command name)))
(define (text-of b) (buffer-substring 0 (buffer-length b) b))
(define (history-node d) (history-current (state-history (send d get-state))))
(define (focus! v) (send v on-focus #t) (pump 2))   ; focus moving into a pane, as the window does it
(define (caret-of v) (send v get-caret))
(define (selection-of v) (call-with-values (lambda () (send v get-selection)) cons))

;; Opens name, splits it, and gives (values tab document top-pane bottom-pane).
(define (open-split! name text)
  (define b (open! name text))
  (define d (engine-document-of b))
  (check-true (enabled? 'split-view) "View > Split is offered on an engine tab")
  (check-false (enabled? 'close-pane) "nothing to close before a split")
  (run! 'split-view)
  (define panes (main-panes))
  (check-equal? (length panes) 2 "two panes")
  (values b d (car panes) (cadr panes)))

;; ---- plain text --------------------------------------------------------------------------------

(test-case "Split shows the document twice: one tab, one document, two views"
  (define-values (b d top bottom) (open-split! "two.txt" "Alpha beta gamma.\nDelta epsilon.\n"))
  (check-equal? (send d get-views) (list top bottom))
  (check-eq? (send d current-view) top "the pane that was there stays the focused one")
  (check-eq? (current-view) top)
  (check-true (send top active?)) (check-false (send bottom active?))
  (check-equal? (length (send (main-tabs) get-children)) 1 "the tab strip holds one panel")
  (check-equal? (send (car (send (main-tabs) get-children)) get-children) (list top bottom))
  (check-equal? (length (visible-buffers)) 1 "the document is listed once")
  (check-false (enabled? 'split-view) "already split")
  (check-true (enabled? 'close-pane))
  (run! 'close-pane))

(test-case "an edit in one pane appears in the other, whose caret maps through it"
  (define-values (b d top bottom) (open-split! "edit.txt" "Alpha beta gamma.\nDelta epsilon.\n"))
  (send d set-position 18)                                 ; the top pane: line 2's start
  (focus! bottom)
  (send d set-position 6 10)                               ; the bottom pane: "beta"
  (focus! top)
  (check-equal? (selection-of bottom) '(6 . 10) "the bottom pane kept its selection")
  (check-equal? (selection-of top) '(18 . 18) "the top pane has its own caret back")
  (insert-text "Dear " b)                                   ; typed in the top pane, at its caret
  (check-equal? (text-of b) "Alpha beta gamma.\nDear Delta epsilon.\n")
  (check-equal? (caret-of top) 23)
  (check-equal? (selection-of bottom) '(6 . 10) "an edit after it leaves the bottom pane's selection")
  (send d set-position 0)
  (insert-text "> " b)
  (check-equal? (selection-of bottom) '(8 . 12) "an edit before it moves it with the text: still \"beta\"")
  (check-equal? (send d document-text 8 12) "beta")
  (run! 'close-pane))

(test-case "moving between panes adds no undo step, leaves the modified flag, runs no 'text-changed"
  (define-values (b d top bottom) (open-split! "quiet.txt" "One two three.\n"))
  (define node (history-node d))
  (define changed 0)
  (define (on-changed b) (set! changed (add1 changed)))
  (add-hook! 'text-changed on-changed)
  (define watched 0)
  (define (watch cs) (set! watched (add1 watched)))
  (send d add-changes-watcher! watch)
  (send d set-position 4)
  (focus! bottom)
  (send d set-position 8)
  (focus! top)
  (focus! bottom)
  (check-eqv? (history-node d) node "no undo step")
  (check-false (send d can-undo?))
  (check-false (send b is-modified?) "not modified")
  (check-equal? changed 0 "no 'text-changed")
  (check-equal? watched 0 "no change watcher told of a change")
  (remove-hook! 'text-changed on-changed)
  (send d remove-changes-watcher! watch)
  (run! 'close-pane))

(test-case "a click in the other pane makes it the focused one before it places the caret there"
  (define-values (b d top bottom) (open-split! "click.txt" "First line here.\nSecond line here.\n"))
  (send d set-position 3)
  (send bottom on-event (new mouse-event% [event-type 'left-down] [x 400] [y 20]))
  (send bottom on-event (new mouse-event% [event-type 'left-up] [x 400] [y 20]))
  (pump 2)
  (check-eq? (send d current-view) bottom)
  (check-equal? (selection-of top) '(3 . 3) "the top pane's caret did not move")
  (check-not-equal? (caret-of bottom) 3 "the click placed the bottom pane's caret")
  (run! 'close-pane))

(test-case "Undo is the document's: in either pane it steps back the last change made in either"
  (define-values (b d top bottom) (open-split! "undo.txt" "abc\n"))
  (send d set-position 3)
  (insert-text "1" b)                                       ; in the top pane
  (focus! bottom)
  (send d set-position 0)
  (insert-text "2" b)                                       ; in the bottom pane
  (check-equal? (text-of b) "2abc1\n")
  (focus! top)
  (send d undo)                                             ; chosen in the top pane: the bottom's edit
  (check-equal? (text-of b) "abc1\n")
  (check-eq? (send d current-view) top)
  (check-equal? (caret-of top) 0 "the restored selection lands in the pane where Undo was chosen")
  (send d undo)
  (check-equal? (text-of b) "abc\n")
  (send d redo) (send d redo)
  (check-equal? (text-of b) "2abc1\n")
  (run! 'close-pane))

(test-case "the current buffer's selection is the focused pane's: commands act there"
  (define-values (b d top bottom) (open-split! "cmd.txt" "one two three\n"))
  (send d set-position 4 7)
  (focus! bottom)
  (send d set-position 8 13)
  (check-eq? (current-buffer) b)
  (check-equal? (list (buffer-selection-start) (buffer-selection-end)) '(8 13) "the bottom pane's")
  (run! 'copy-line)            ; any command: nothing in it reads the top pane
  (insert-text "THREE")
  (check-equal? (text-of b) "one two THREE\n" "the seam's edit replaced the bottom pane's selection")
  (check-equal? (selection-of top) '(4 . 7) "the top pane's selection stayed on \"two\"")
  (run! 'close-pane))

(test-case "closing the focused pane leaves the other, active, with its own caret"
  (define-values (b d top bottom) (open-split! "close.txt" "Alpha beta gamma.\n"))
  (send d set-position 2)
  (focus! bottom)
  (send d set-position 11 16)
  (focus! top)
  (focus! bottom)
  (run! 'close-pane)                                        ; the bottom pane, focused
  (check-equal? (send d get-views) (list top))
  (check-eq? (send d current-view) top)
  (check-true (send top active?))
  (check-equal? (selection-of top) '(2 . 2) "the pane left has its own caret")
  (check-equal? (send (main-tabs) get-children) (list top) "the pane takes the panel's place")
  (check-equal? (main-panes) (list top))
  (check-eq? (main-document-view) top)
  ;; closing the other one this time: the first pane goes, the second stays and is the tab's view
  (run! 'split-view)
  (define bottom2 (cadr (main-panes)))
  (send d set-position 5)
  (focus! bottom2)
  (send d set-position 0 5)
  (focus! top)
  (run! 'close-pane)                                        ; the top pane, focused
  (check-equal? (send d get-views) (list bottom2))
  (check-equal? (selection-of bottom2) '(0 . 5))
  (check-eq? (main-document-view) bottom2)
  (check-equal? (send (main-tabs) get-children) (list bottom2))
  (insert-text "X" b)
  (check-equal? (text-of b) "X beta gamma.\n" "the pane left edits: its selection replaced")
  ;; another tab and back: the split, and its panes, are the document's
  (run! 'split-view)
  (define b2 (open! "other.txt" "Other.\n"))
  (check-equal? (length (main-panes)) 1 "another document shows one pane")
  (set-current-buffer! b) (pump)
  (check-equal? (length (main-panes)) 2 "the split is still there")
  (run! 'close-pane))

(test-case "closing a split tab releases both panes"
  (define-values (b d top bottom) (open-split! "release.txt" "Text.\n"))
  (run! 'close-tab)
  (check-equal? (send d get-views) '())
  (check-false (send d current-view)))

;; ---- Markdown ----------------------------------------------------------------------------------

(test-case "Markdown: each pane keeps its own Formatted or Source"
  (define b (open! "note.md" "# Title\n\nSome **bold** words.\n"))
  (define d (engine-markdown-note b))
  (cond
    [(not d)                                   ; --text%: Markdown is not on the engine there
     (check-false (enabled? 'split-view) "a tab not on the engine cannot split")]
    [else
     (run! 'split-view)
     (define-values (top bottom) (apply values (main-panes)))
     (check-eq? (engine-markdown-view d) 'formatted)
     (focus! bottom)
     (set-markdown-view! b 'source)
     (check-eq? (engine-markdown-view d) 'source)
     (define src-styles (send bottom current-text-styles))
     (define node (history-node d))
     (focus! top)
     (check-eq? (engine-markdown-view d) 'formatted "the top pane is Formatted again")
     (check-eq? (markdown-view b) 'formatted "the status segment and View's checkmark follow the focused pane")
     (check-not-equal? (send top current-text-styles) (send bottom current-text-styles)
                       "the bottom pane still draws Source")
     (check-equal? (send bottom current-text-styles) src-styles)
     (check-eqv? (history-node d) node "switching panes is no undo step")
     (check-false (send b is-modified?))
     ;; an edit in the Formatted pane shows in the Source pane
     (send d set-position (buffer-length b))
     (insert-text "More.\n" b)
     (check-equal? (text-of b) "# Title\n\nSome **bold** words.\nMore.\n")
     (focus! bottom)
     (check-eq? (engine-markdown-view d) 'source)
     (check-eq? (markdown-view b) 'source)
     (run! 'close-pane)
     (check-eq? (engine-markdown-view d) 'formatted "the pane left is the Formatted one, with its view")]))

;; ---- code and Docling --------------------------------------------------------------------------

(test-case "a code tab splits as a second view: one colorer, its marks not doubled"
  (define b (open! "prog.rkt" "#lang racket\n(define (f x) \"hi\")\n"))
  (define d (engine-document-of b))
  (cond
    [(not (and d (state-has-code-colors? (send d get-state))))
     (check-false (and (not d) (enabled? 'split-view)))]
    [else
     (pump 30)
     (define (mark-count) (length (decorations-in (state-code-marks (send d get-state)) 0 (buffer-length b))))
     (define marks (mark-count))
     (check-true (> marks 0) "colored")
     (run! 'split-view)
     (define-values (top bottom) (apply values (main-panes)))
     (focus! bottom)
     (pump 30)
     (check-equal? (mark-count) marks "the marks were not doubled")
     (check-equal? (send bottom current-text-styles) (send top current-text-styles) "both panes draw the same colors")
     (run! 'close-pane)]))

(define-runtime-path fixtures "data/docling")
(test-case "a Docling page is refused with a message"
  (define p (build-path dir "page.json"))
  (copy-file (build-path fixtures "2305.03393v1-pg9.json") p #t)
  (define b (open-file! p))
  (set-current-buffer! b) (pump)
  (define said #f)
  (define (on-echo s) (set! said s))
  (add-hook! 'echo on-echo)
  (run! 'split-view)
  (remove-hook! 'echo on-echo)
  (check-equal? (length (main-panes)) (if (engine-document-of b) 1 (length (main-panes))) "not split")
  (when (engine-document-of b)
    (check-equal? said "A Docling page can't be split.")))
