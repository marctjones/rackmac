#lang racket/base
;; View > Split (E2, docs/TEXT-ENGINE-DESIGN.md §5.1): one document shown twice in the real, hidden main
;; window. An edit in one pane appears in the other; each pane keeps its own caret, selection, scroll and
;; (Markdown) Formatted or Source; moving between panes adds no undo step, leaves the modified flag and
;; runs no 'text-changed; Undo is one history for the document and lands in the pane it is chosen in;
;; closing a pane leaves the other, active, with its own caret; what reads the current buffer reads the
;; focused pane's. A code tab's split starts no second colorer job; a Docling page is refused; a tab not on
;; the engine cannot split. Panes are activated as focus and clicks do it (the view's on-focus
;; and on-event), never by a keystroke to the window.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/find/find-highlight.rkt"))   ; Find's matches (the 'match mark kind)
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require rackunit racket/class  racket/file racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt"
         "../rackmac/settings.rkt" "../rackmac/hook.rkt" "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ext/markdown/md-view-commands.rkt"
         "../rackmac/ext/docling/lang-docling.rkt"
         (only-in "../rackmac/buffer-api.rkt" buffer-selection-start buffer-selection-end insert-text
                  buffer-length buffer-substring)
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view-core.rkt"
         (only-in "../rackmac/text-engine/layout.rkt" state-text-styles text-style-runs->vector)
         (only-in "../rackmac/ext/markdown/md-engine-styles.rkt" state-md-view md-styles-build-count)
         (only-in "../rackmac/ext/markdown/md-engine-view.rkt" engine-markdown-note engine-markdown-view)
         (only-in "../rackmac/ext/code-languages/colors.rkt" state-has-code-colors? state-code-marks state-code-in-flight)
         "../rackmac-text/main.rkt")

(define f (open-test-window!))                  ; hidden: show is never called
(send f reflow-container)
(define (pump [n 5]) (for ([i n]) (pump-for! 0.01)))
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
;; A pane activated as a click does it: a real button-down through the view's on-event (the middle
;; button, which places no caret, so each test sets the caret it means). on-focus is checked once below.
(define (focus! v) (send v on-event (new fake-mouse-event% [event-type 'middle-down] [x 10] [y 10])) (pump 2))
;; Transactions dispatched on d's shared document from now on (a list, newest first, in a box).
(define (watch-dispatches d)
  (define seen (box '()))
  (doc-watch! (send d get-shared-doc) (lambda (old new tr) (set-box! seen (cons tr (unbox seen)))))
  seen)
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
  (send bottom on-focus #t) (pump 2)
  (check-eq? (send d current-view) bottom "keyboard focus moving into a pane makes it the focused one")
  (focus! top)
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
  (send bottom on-event (new fake-mouse-event% [event-type 'left-down] [x 400] [y 20]))
  (send bottom on-event (new fake-mouse-event% [event-type 'left-up] [x 400] [y 20]))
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

;; ---- scrolling -------------------------------------------------------------------------------

(define long-text (apply string-append (for/list ([i 400]) (format "Line ~a of a long note.\n" i))))
(define (wheel v code) (send v on-char (new fake-key-event% [key-code code])) (pump 2))

(test-case "each pane scrolls on its own; the wheel scrolls the other pane without making it the focused one"
  (define-values (b d top bottom) (open-split! "long.txt" long-text))
  (check-eq? (send d current-view) top)
  (check-true (let-values ([(w h) (send bottom get-client-size)]) (> h 0)) "the panes have a size")
  (define top0 (send top get-top))
  (wheel bottom 'wheel-down) (wheel bottom 'wheel-down) (wheel bottom 'wheel-down)
  (check-eq? (send d current-view) top "the wheel did not move the focus")
  (check-true (send top active?))
  (define bottom-top (send bottom get-top))
  (check-true (> bottom-top 0) "the bottom pane scrolled")
  (check-equal? (send top get-top) top0 "the top pane did not")
  ;; an edit above the bottom pane's top keeps it on the same text
  (define first-line (send d document-text bottom-top (+ bottom-top 10)))
  (send d set-position 0)
  (insert-text "A new first line.\n" b)
  (check-equal? (send d document-text (send bottom get-top) (+ (send bottom get-top) 10)) first-line)
  ;; the focused pane scrolls without moving the other
  (wheel top 'wheel-down)
  (check-true (> (send top get-top) 0))
  (check-equal? (send d document-text (send bottom get-top) (+ (send bottom get-top) 10)) first-line)
  (run! 'close-pane))

(test-case "Split leaves the keyboard in the pane that was there; replacing the document closes the split"
  (define-values (b d top bottom) (open-split! "reload.txt" "Before.\n"))
  (check-eq? (current-view) top)
  (display-to-file "After.\n" (send b get-path) #:exists 'replace)
  (reload-buffer! b)
  (pump)
  (define d2 (engine-document-of b))
  (check-not-eq? d2 d "a reload attaches a new document")
  (check-equal? (send d get-views) '() "the old document's panes were released")
  (check-equal? (length (main-panes)) 1 "the new document shows one pane: the split closed with the old one")
  (check-eq? (main-document-view) (send d2 current-view))
  (check-equal? (send (main-tabs) get-children) (list (main-document-view)))
  (check-true (enabled? 'split-view) "and it can split again")
  (check-equal? (text-of b) "After.\n"))

;; ---- an edit group, and hover ------------------------------------------------------------------

(test-case "while an edit group is open the other pane does not take over, and Close Pane waits"
  (define-values (b d top bottom) (open-split! "group.txt" "one two three\n"))
  (send d set-position 4)
  (focus! bottom) (send d set-position 8) (focus! top)
  (send d begin-edit-sequence)
  (dynamic-wind
   void
   (lambda ()
  (insert-text "ONE " b)
  (send bottom on-event (new fake-mouse-event% [event-type 'left-down] [x 10] [y 10]))
  (send bottom on-event (new fake-mouse-event% [event-type 'left-up] [x 10] [y 10]))
  (send bottom on-char (new fake-key-event% [key-code #\z]))
  (check-eq? (send d current-view) top "the switch is refused inside the group")
  (check-false (send bottom active?))
  (check-false (enabled? 'close-pane) "Close Pane is dimmed while the group is open")
  (run! 'close-pane)
  (check-equal? (length (main-panes)) 2 "and refused when run")
  (check-false (send d release-one-view! top) "the document refuses to release the active view"))
   (lambda () (send d end-edit-sequence)))   ; a failed check must not leave the group open
  (check-equal? (text-of b) "one ONE two three\n" "the refused click and key changed nothing: only the group's edit")
  (check-equal? (selection-of bottom) '(12 . 12) "the bottom pane's own caret, mapped through the group")
  (focus! bottom)
  (check-eq? (send d current-view) bottom "after the group, the switch works")
  (run! 'close-pane)
  (check-eq? (send d current-view) top))

(test-case "the pointer over an inactive pane dispatches nothing (a heading's triangle is the active pane's)"
  (define b (open! "hover.md" "# Heading one\n\nText.\n\n## Heading two\n\nMore.\n"))
  (define d (engine-markdown-note b))
  (when d
    (run! 'split-view)
    (define-values (top bottom) (apply values (main-panes)))
    (define seen (watch-dispatches d))
    (for ([y '(15 20 25 60 90 120)])
      (send bottom on-event (new fake-mouse-event% [event-type 'motion] [x 120] [y y])))
    (send bottom on-event (new fake-mouse-event% [event-type 'leave] [x 0] [y 0]))
    ;; no pump: a hover dispatches at once, and a spell check's result only when the loop yields
    (check-equal? (unbox seen) '() "no transaction from the inactive pane's hover")
    (for ([y '(15 20 25 60 90 120)])
      (send top on-event (new fake-mouse-event% [event-type 'motion] [x 120] [y y])))
    (check-true (pair? (unbox seen)) "the active pane's hover still shows a heading's triangle")
    (send top on-event (new fake-mouse-event% [event-type 'leave] [x 0] [y 0]))   ; stops its modifier timer
    (run! 'close-pane)))

;; ---- Markdown ----------------------------------------------------------------------------------

(test-case "Markdown: each pane keeps its own Formatted or Source"
  (define b (open! "note.md" "# Title\n\nSome **bold** words.\n"))
  (define d (engine-markdown-note b))
  (check-not-false d "the note opens in the engine")
  (cond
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
     (send d set-position 2)                                 ; a caret move in the Formatted pane
     (insert-text "My " b)
     (for ([v (list top bottom)])
       (check-equal? (send v current-text-styles) (text-style-runs->vector (state-text-styles (send v get-view-state)))
                     "each pane's kept runs are its state's, after an edit and a caret move"))
     (check-eq? (state-md-view (send bottom get-view-state)) 'source)
     ;; the other pane's view is applied again after every shared change; a change that leaves the
     ;; parse and the text builds nothing (md-engine-styles.rkt's memo)
     (define (builds) (md-styles-build-count))
     (send bottom get-view-state)
     (define n0 (builds))
     (send d set-kind-marks! 'match '((0 . 2)))                     ; Find's matches: not the text, not the parse
     (send bottom get-view-state)
     (check-equal? (builds) n0 "a Find change rebuilt nothing")
     (send top on-event (new fake-mouse-event% [event-type 'motion] [x 120] [y 15]))   ; the active pane's hover
     (send top on-event (new fake-mouse-event% [event-type 'leave] [x 0] [y 0]))
     (send bottom get-view-state)
     (check-equal? (builds) n0 "nor a heading's hover")
     (insert-text "x" b)                                      ; an edit: the text changed
     (send bottom get-view-state)
     (check-true (> (builds) n0) "an edit builds the other pane's view")
     (define n1 (builds))
     (run-hook 'theme-changed)
     (send d set-kind-marks! 'match '())
     (send bottom get-view-state)
     (check-true (> (builds) n1) "after a theme change the memo is gone")
     (let ([m (selection-main (editor-state-selection (send bottom get-view-state)))])
       (check-equal? (cons (sel-range-from m) (sel-range-to m)) (selection-of bottom)
                     "the Source pane draws with its own selection (what follows the caret follows its own)"))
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
     (check-true (> (mark-count) 0) "colored")
     (run! 'split-view)
     (define-values (top bottom) (apply values (main-panes)))
     ;; a job starts with a request transaction, which puts its token in flight: count those
     (define started 0)
     (doc-watch! (send d get-shared-doc)
                 (lambda (old new tr) (when (and (not (state-code-in-flight old)) (state-code-in-flight new))
                                        (set! started (add1 started)))))
     (focus! bottom)
     (send d set-position 13)
     (insert-text "(define y 2)\n" b)
     (pump 30)
     (check-equal? started 1 "one edit, one coloring job: the second view started none")
     (check-false (state-code-in-flight (send d get-state)) "and it finished")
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
  (check-true (and (engine-document-of b) #t) "the page is on the engine, where Split could reach it")
  (check-true (enabled? 'split-view) "offered, so the refusal is the command's")
  (check-equal? (length (main-panes)) 1 "not split")
  (check-equal? said "A Docling page can't be split."))
