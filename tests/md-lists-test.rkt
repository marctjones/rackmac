#lang racket/base
;; Enter, Tab and Shift+Tab in Markdown lists (#337, docs/UI-DESIGN.md §2.2 and §2.4): Enter
;; continues a bullet, a renumbering ordered item and a task item; Enter on an empty item ends
;; the list; Tab/Shift+Tab indent and outdent a list item; all three fall through to the plain
;; editor commands outside a list item (and outside Markdown), and work inside a block quote.
;; In a list the keys reach them through the list-item region (md-lists.rkt).
;; Driven through the real (hidden) window and the real keymaps.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require "mod-key.rkt")   ; the host's Mod key for faked shortcuts
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Language, so a Racket tab is one
(require (only-in "../rackmac/mode.rkt" find-mode))
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/gui/base
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/buffer.rkt" "../rackmac/platform.rkt"
         "../rackmac/ext/markdown/md-lists.rkt"
         "../rackmac/ext/markdown/md-tables.rkt"   ; markdown-mode's keymap binds table-tab/-enter first, falling through to md-lists
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring
                  set-buffer-selection! buffer-selection-start buffer-regions-at)
         (only-in "../rackmac/cheatsheet.rkt" region-shortcut-rows)
         (only-in "../rackmac/input.rkt" dispatch-key-event)
         (only-in "../rackmac/ext/text-tools/record-actions.rkt" last-recording replay-step! repeat-step step-command)
         (only-in "../rackmac/buffer.rkt" call-with-region-key)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

(define f (make-main-frame))
(define (pump [n 3]) (for ([i n]) (sleep/yield 0.01)))

;; A note opens in the engine; the test drives it through rackmac/api, and sends undo, the modified flag and keys
;; to the engine's document and view.
(define (note text)
  (define b (new-buffer! "lists.md" #:mode 'markdown-mode))
  (insert-text text b)
  (send (engine-document-of b) set-modified #f)
  (set-current-buffer! b)
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (sel! b s [e s]) (set-buffer-selection! s e b))
;; An engine note takes keys in its view, which runs the command after the key's callback returns;
;; another tab, through the frame's key path (input.rkt).
(define (key! b ev)
  (define d (engine-document-of b))
  (if d (send (send d current-view) on-char ev) (dispatch-key-event b ev))
  (pump))
(define (kev code #:shift [shift #f])
  (new key-event% [key-code code] [shift-down shift]))

;; ---- Enter --------------------------------------------------------------------------------

(test-case "Enter continues a bulleted item"
  (define b (note "- one\n- two"))
  (sel! b 5)                  ; end of "- one"
  (run-command 'markdown-enter)
  (check-equal? (text b) "- one\n- \n- two")
  (check-equal? (buffer-selection-start b) 8))

(test-case "Enter renumbers a continued ordered item, and the ones after it"
  (define b (note "1. one\n2. two"))
  (sel! b 6)                  ; end of "1. one"
  (run-command 'markdown-enter)
  (check-equal? (text b) "1. one\n2. \n3. two"))

(test-case "Enter carries over an open task marker"
  (define b (note "- [ ] one"))
  (sel! b (buffer-length b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "- [ ] one\n- [ ] "))

(test-case "Enter on an empty item ends the list"
  (define b (note "- one\n- "))
  (sel! b (buffer-length b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "- one\n\n" "the marker goes, and a blank line keeps what is typed next out of item one")
  (check-equal? (buffer-selection-start b) (buffer-length b)))

(test-case "Enter works inside a block quote"
  (define b (note "> - one"))
  (sel! b (buffer-length b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "> - one\n> - "))

(test-case "Enter with a selection falls through to plain Newline and Indent"
  (define b (note "- one"))
  (sel! b 2 5)                ; "one" selected
  (run-command 'markdown-enter)
  (check-equal? (text b) "- \n"))

(test-case "Enter outside a list item falls through to plain Newline and Indent"
  (define b (note "  plain text"))
  (sel! b 2)
  (run-command 'markdown-enter)
  (check-equal? (text b) "  \n  plain text" "keeps the line's indentation, like newline-and-indent"))

;; ---- Tab / Shift+Tab ------------------------------------------------------------------------

(test-case "Tab indents a list item; Shift+Tab outdents it"
  (define b (note "- one\n- two"))
  (sel! b 8)                  ; inside "two"
  (run-command 'markdown-indent)
  (check-equal? (text b) "- one\n  - two")
  (sel! b 10)                 ; still inside "two", now indented
  (run-command 'markdown-outdent)
  (check-equal? (text b) "- one\n- two"))

(test-case "Tab on a list's first item is a no-op (nothing to indent under)"
  (define b (note "- one"))
  (sel! b 2)
  (run-command 'markdown-indent)
  (check-equal? (text b) "- one"))

(test-case "Tab outside a list keeps the normal Insert Indent behavior"
  (parameterize ([current-platform 'mac])
    (define b (note "plain"))
    (sel! b 0)
    (key! b (kev #\tab))
    (check-equal? (text b) "  plain")))

(test-case "Shift+Tab outside a list keeps the normal Outdent Lines behavior"
  (parameterize ([current-platform 'mac])
    (define b (note "  plain"))
    (sel! b 2 2)
    (key! b (kev #\tab #:shift #t))
    (check-equal? (text b) "plain")))

(test-case "Shift+Tab in a list item outdents it, by key"
  (parameterize ([current-platform 'mac])
    (define b (note "- one\n  - two"))
    (sel! b 12)                 ; inside "two"
    (key! b (kev #\tab #:shift #t))
    (check-equal? (text b) "- one\n- two")))

(test-case "Indent and Outdent List Item apply only in list text: by name elsewhere they leave the note as it is"
  (define b (note "plain\n\n- one\n- two"))
  (sel! b 2)
  (check-false (command-enabled? (find-command 'markdown-indent)) "dimmed in the palette outside a list")
  (check-false (command-enabled? (find-command 'markdown-outdent)))
  (run-command 'markdown-indent)
  (run-command 'markdown-outdent)
  (check-equal? (text b) "plain\n\n- one\n- two")
  (sel! b 16)                 ; inside "two"
  (check-true (command-enabled? (find-command 'markdown-indent)) "lit in a list item")
  (check-true (command-enabled? (find-command 'markdown-outdent))))

;; The list-item region (md-lists.rkt) sends Enter, Tab and Shift+Tab to these commands, and a disabled
;; command's key does nothing (#398): so the region must hold the caret exactly where they apply.
(test-case "the list-item region holds the caret exactly where Indent List Item applies"
  (define notes
    (list "- one\n- two\n"
          "1. one\n2. two\n\n3. three\n"
          "- one\n\n  more para\n- two\n"
          "- one\n  ```\n  code\n  ```\n- two\n"
          "- one\n  - nested\n    - deeper\nplain\n"
          "> - quoted\n> - item\n"
          "- [ ] task\n- [x] done\n"
          "- | a | b |\n  |---|---|\n  | 1 | 2 |\n"
          "- \n- empty above\n"
          "# Head\n\n- one\n\ntext after\n"
          "- # heading item\n- two\n"
          "* star\n+ plus\n\n10) ten\n"))
  (define checked
    (for*/sum ([src (in-list notes)]
               [view (in-list '(formatted source))]
               [b (in-value (let ([b (note src)]) (when (eq? view 'source) (run-command 'toggle-markdown-view)) b))]
               [pos (in-range 0 (add1 (buffer-length b)))])
      (sel! b pos)              ; the Formatted view may move a caret out of hidden markup
      (check-equal? (and (memq 'list-item (buffer-regions-at (buffer-selection-start b) b)) #t)
                    (command-enabled? (find-command 'markdown-indent))
                    (format "~s, ~a, at ~a (caret ~a)" src view pos (buffer-selection-start b)))
      1))
  (check-true (> checked 500)))

(test-case "Enter and Tab behave the same in the Markdown Source view"
  (define b (note "- one\n- two"))
  (run-command 'toggle-markdown-view)      ; -> Source
  (sel! b 5)
  (run-command 'markdown-enter)
  (check-equal? (text b) "- one\n- \n- two")
  (sel! b 13)                 ; inside "two", now on its own line
  (run-command 'markdown-indent)
  (check-equal? (text b) "- one\n- \n  - two"))

;; ---- scoping: prose only ----------------------------------------------------------------------

(test-case "outside Markdown, Tab keeps its plain behavior"
  ;; prog-mode, the plain code Language: racket-mode's own Tab reindents by Racket's rules (racket-editing.rkt).
  (check-not-false (find-mode 'prog-mode) "prog-mode is registered: its Language is required above")
  (parameterize ([current-platform 'mac])
    (define b (new-buffer! "lists.txt" #:mode 'prog-mode #:text "(+ 1 2)"))
    (set-current-buffer! b)
    (sel! b 0)
    (key! b (kev #\tab))
    (check-equal? (text b) "  (+ 1 2)" "plain Tab behavior")))

;; ---- key dispatch through the real keymaps ---------------------------------------------------

(test-case "Enter and Tab dispatch through markdown-mode's own keymap, ahead of the global one"
  (parameterize ([current-platform 'mac])
    (define b (note "- one"))
    (sel! b (buffer-length b))
    (key! b (kev #\return))
    (check-equal? (text b) "- one\n- ")
    (sel! b (buffer-length b))
    (key! b (kev #\tab))
    (check-equal? (text b) "- one\n  - " "indents under the previous item")
    (define b2 (note "plain"))
    (sel! b2 0)
    (key! b2 (kev #\tab))
    (check-equal? (text b2) "  plain" "outside a list, Tab still inserts an indent")))

;; ---- Record Actions and Repeat: a list key is kept as the key ---------------------------------------
;; docs/REGION-KEYMAP-DESIGN.md §7: Enter, Tab and Shift+Tab in a list item reach the list commands through
;; the list-item region; a recording and Repeat keep them as the key, resolved again where they are
;; replayed, so they do what the key does there, as before regions (when Tab in a list ran table-tab).

;; the frame's key path (input.rkt), which tells the recorder a region's key started the command
(define (frame-key! b ev) (dispatch-key-event b ev) (pump))

(define (record thunk)
  (run-command 'start-recording)
  (thunk)
  (run-command 'stop-recording)
  (last-recording))

(test-case "a recording keeps Enter, Tab and Shift+Tab in a list as keys, and replays them by key"
  (parameterize ([current-platform 'mac])
    (define b (note "- one\n- two"))
    (define steps
      (record (lambda ()
                (sel! b 11)                       ; end of "two"
                (frame-key! b (kev #\tab))        ; "- one\n  - two"
                (frame-key! b (kev #\tab #:shift #t))
                (sel! b (buffer-length b))
                (frame-key! b (kev #\return)))))
    (check-equal? (text b) "- one\n- two\n- ")
    (check-equal? steps '((key "Tab") (key "Shift-Tab") (key "Enter")))
    ;; #123: a recording is saved with write and read back with read
    (define back (read (open-input-string (format "~s" steps))))
    (check-equal? back steps)
    ;; replayed in a list: the list commands
    (define l (note "- a\n- b"))
    (sel! l 7)
    (check-eq? (step-command (car back)) 'markdown-indent "Tab in a list item runs Indent List Item")
    (replay-step! (car back))
    (check-equal? (text l) "- a\n  - b")
    ;; replayed on a plain line: what Tab does there
    (define p (note "plain"))
    (sel! p 0)
    (check-eq? (step-command (car back)) 'table-tab)
    (replay-step! (car back))
    (check-equal? (text p) "  plain" "an indent, as a recorded Tab gave before regions")
    ;; replayed in a table: the next cell, as table-tab (what Tab recorded before regions) gives
    (define table "| a | b |\n|---|---|\n| 1 | 2 |\n")
    (define t (note table))
    (sel! t 2)
    (replay-step! (car back))
    (define t0 (note table))
    (sel! t0 2)
    (run-command 'table-tab)
    (check-equal? (text t) (text t0))
    (check-equal? (buffer-selection-start t) (buffer-selection-start t0) "Tab in a table moves to the next cell")))

(test-case "a list command run by name, from the palette or a menu, is still recorded by name"
  (define b (note "- one\n- two"))
  (sel! b 8)
  (check-equal? (record (lambda () (run-command 'markdown-indent))) '(markdown-indent))
  (check-equal? (text b) "- one\n  - two"))

(test-case "Repeat after Tab in a list does what Tab does where it repeats, as before regions"
  (parameterize ([current-platform 'mac])
    (define b (note "- a\n- b\n- c\n\nplain"))
    (sel! b 7)                                    ; in "b"
    (frame-key! b (kev #\tab))
    (check-equal? (text b) "- a\n  - b\n- c\n\nplain")
    (check-equal? (repeat-step) '(key "Tab"))
    (sel! b 13)                                   ; end of "c"
    (run-command 'repeat)
    (check-equal? (text b) "- a\n  - b\n  - c\n\nplain" "in a list: Indent List Item")
    (sel! b 17)                                   ; start of "plain"
    (run-command 'repeat)
    (check-equal? (text b) "- a\n  - b\n  - c\n\n  plain" "on a plain line: an indent")
    (check-equal? (repeat-step) '(key "Tab") "still the key after a Repeat that ran table-tab")
    (sel! b 2)                                    ; back in "a"
    (run-command 'repeat)
    (check-equal? (text b) "- a\n  - b\n  - c\n\n  plain"
                  "on the list's first item: nothing to indent under, as before")))

(test-case "only the command a region's key started is kept as the key"
  (define b (note "- one\n  - two"))
  (sel! b 12)
  ;; as if a nested event loop ran another command while Tab's was running
  (check-equal? (record (lambda ()
                          (call-with-region-key (cons "Tab" 'markdown-indent)
                                                (lambda () (run-command 'markdown-outdent)))))
                '(markdown-outdent)))

;; Before regions the step was table-tab, which does not apply outside Markdown, so F4 in a code tab
;; said so; the key step is Tab, which applies there, so F4 indents the code line as Tab would.
(test-case "Repeat after Tab in a list, in a code tab: Tab's own meaning there"
  (check-not-false (find-mode 'prog-mode) "prog-mode is registered: its Language is required above")
  (parameterize ([current-platform 'mac])
    (define b (note "- a\n- b"))
    (sel! b 7)
    (frame-key! b (kev #\tab))
    (define r (new-buffer! "repeat.txt" #:mode 'prog-mode #:text "(+ 1 2)"))
    (set-current-buffer! r)
    (sel! r 0)
    (run-command 'repeat)
    (check-equal? (text r) "  (+ 1 2)")))

;; The lead's matrix (answer 5): Enter, Tab and Shift+Tab pressed in a list item, through both key paths
;; (the view's own, text-engine/document.rkt's route-key; and the frame's, input.rkt), are recorded as the
;; key, survive write and read, and replayed or repeated in a list, a table, a table inside a list item
;; and plain text do what that key did there before regions: the list command in a list item, the table
;; command (table-enter, table-tab, table-shift-tab, which fall through to the core commands) elsewhere.
(define key-cases
  ;; key, its event, where pressing it in a list changes the note, the list command
  (list (list "Tab" (lambda () (kev #\tab)) "- a\n- b" 7 'markdown-indent 'table-tab)
        (list "Shift-Tab" (lambda () (kev #\tab #:shift #t)) "- a\n  - b" 9 'markdown-outdent 'table-shift-tab)
        (list "Enter" (lambda () (kev #\return)) "- a" 3 'markdown-enter 'table-enter)))
(define contexts
  ;; name, text, caret, whether it is list text
  (list (list "a list item" "- a\n  - b\n  - c" 15 #t)
        (list "a table" "| a | b |\n|---|---|\n| 1 | 2 |\n" 2 #f)
        (list "a table in a list item" "- | a | b |\n  |---|---|\n  | 1 | 2 |\n" 4 #f)
        (list "plain text" "  plain" 4 #f)))
(define key-paths (list (cons "the view (route-key)" key!) (cons "the frame (input.rkt)" frame-key!)))

(test-case "Enter, Tab and Shift+Tab in a list: recorded as the key on both paths; replay and Repeat as before regions"
  (parameterize ([current-platform 'mac])
    (for* ([path (in-list key-paths)] [kc (in-list key-cases)])
      (define-values (spec ev src at list-cmd other-cmd) (apply values kc))
      (define label (format "~a by ~a" spec (car path)))
      (define (press!)
        (define s (note src))
        (sel! s at)
        ((cdr path) s (ev))
        (check-not-equal? (text s) src (format "~a changes the list" label)))
      (define steps (record press!))
      (check-equal? steps (list (list 'key spec)) label)
      (define step (read (open-input-string (format "~s" (car steps)))))
      (check-equal? step (car steps) (format "~a: written and read back (#123)" label))
      (for ([c (in-list contexts)])
        (define-values (where ctx caret in-list?) (apply values c))
        (define expected
          (let ([o (note ctx)])
            (sel! o caret)
            (run-command (if in-list? list-cmd other-cmd))
            (list (text o) (buffer-selection-start o))))
        (define replayed
          (let ([r (note ctx)])
            (sel! r caret)
            (replay-step! step)
            (list (text r) (buffer-selection-start r))))
        (check-equal? replayed expected (format "~a, replayed in ~a" label where))
        (press!)
        (check-equal? (repeat-step) (list 'key spec) (format "~a: Repeat keeps the key" label))
        (define repeated
          (let ([r (note ctx)])
            (sel! r caret)
            (run-command 'repeat)
            (list (text r) (buffer-selection-start r))))
        (check-equal? repeated expected (format "~a, repeated in ~a" label where))))))

(test-case "on both paths, another key in a list item and a list command from the palette are recorded by name"
  (parameterize ([current-platform 'mac])
    (for ([path (in-list key-paths)])
      (define b (note "- one\n- two"))
      (sel! b 8)                                      ; in "two"
      (define steps (record (lambda () ((cdr path) b (new key-event% [key-code #\a] [meta-down (mod-meta? #t)] [control-down (mod-control? #t)])))))
      (check-equal? steps '(select-all) (format "Command-A by ~a" (car path)))))
  (define b (note "- one\n- two"))
  (sel! b 8)
  (check-equal? (record (lambda () (run-command 'markdown-indent))) '(markdown-indent)))

;; CONTEXT (docs/COMMAND-CONTEXT-DESIGN.md): the view queues a key's command, which runs after the key's
;; callback returns; route-key gives it to the tab that got the key (run-key-command), so a focus change
;; in between does not send it to another tab.
(test-case "a key queued for one note runs there after the focus moves to another"
  (parameterize ([current-platform 'mac])
    (define other (note "plain"))
    (define a (note "- a\n- b"))
    (sel! a 7)
    (send (send (engine-document-of a) current-view) on-char (kev #\tab))   ; queued, not run yet
    (set-current-buffer! other)
    (pump)
    (check-equal? (text a) "- a\n  - b" "the note that got Tab is indented")
    (check-equal? (text other) "plain" "the focused note is untouched")))

;; The Keyboard Shortcuts dialog lists the keys a region binds, under where they apply (it listed none).
(test-case "the list's Tab, Shift-Tab and Enter are listed as keys that apply \"In a list\""
  (define rows (filter (lambda (r) (equal? (car r) "In a list")) (region-shortcut-rows)))
  (define (keys-of name) (for/first ([r rows] #:when (eq? (list-ref r 4) name)) (list (caddr r) (cadddr r))))
  (check-equal? (keys-of 'markdown-indent) '("⇥" "Tab"))
  (check-equal? (keys-of 'markdown-outdent) '("⇧⇥" "Shift+Tab"))
  (check-equal? (keys-of 'markdown-enter) '("↩" "Enter"))
  (check-equal? (cadr (assq 'markdown-indent (map (lambda (r) (list (list-ref r 4) (cadr r))) rows)))
                (command-title (find-command 'markdown-indent))))
