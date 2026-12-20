#lang racket/base
;; Repeat (docs/PLAN-2026-12-18-BEYOND-EMACS.md §6 question 6, §10): Edit > Repeat, F4 (and Cmd-Y on the
;; Mac), runs the last command that changed the document again, among those Record Actions would record,
;; with the values it was given, and asks nothing. Motions, Save and a tab switch never become the step;
;; typing or Undo after it turns Repeat off; a command picked in the palette is the step, not the palette.
;; Notes in a hidden window (record-actions.rkt's header says what Repeat repeats and what it does not).
(require "no-front.rkt")        ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: Save writes a file, and settings must not be the person's
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/gui/base racket/file racket/list
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt" "../rackmac/editor.rkt"
         "../rackmac/hook.rkt" "../rackmac/input.rkt" "../rackmac/keymap.rkt" "../rackmac/platform.rkt"
         "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ext/markdown/md-view-commands.rkt" "../rackmac/ext/markdown/md-format.rkt"
         "../rackmac/ext/markdown/md-lists.rkt" "../rackmac/ext/markdown/md-tables.rkt"
         "../rackmac/ext/text-tools/record-actions.rkt" "../rackmac/ui/palette.rkt"
         (only-in "../rackmac/owner.rkt" make-extension current-extension unload-extension!)
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring set-buffer-selection!)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac-markdown/main.rkt" set-heading-keywords! default-heading-keywords))

(define f (make-main-frame))   ; hidden: show is never called

(define (ed b) (engine-document-of b))
(define (note text #:name [name "repeat.md"])
  (define b (new-buffer! name #:mode 'markdown-mode))
  (insert-text text b)
  (send (ed b) set-modified #f)
  (set-current-buffer! b)
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (sel! b s [e s]) (set-buffer-selection! s e b))
;; Inserts at pos, as typing there would: not a command.
(define (ins! b pos str) (sel! b pos) (insert-text str b))
(define (repeat-on?) (command-enabled? (find-command 'repeat)))
;; Repeat as a person runs it, with no answers to give: asking anything would fail.
(define (repeat!) (call-with-answers '() (lambda () (run-command 'repeat))))

(define (key-press code #:shift [shift? #f] #:word-mod [word? #f] #:mod [mod? #f])
  (new key-event% [key-code code] [shift-down shift?]
       [meta-down (and mod? (mac?))]
       [alt-down (and word? (mac?))] [control-down (or (and word? (not (mac?))) (and mod? (not (mac?))))]))

;; Commands under test.
(define ran '())
(define (ran!) (begin0 (reverse ran) (set! ran '())))
;; Two asked values, put around the selection.
(define-command (rp-around [left (ask-text "Before")] [right (ask-text "After")])
  #:help "Test."
  (define b (current-buffer))
  (set! ran (cons (list left right) ran))
  (define e (send (ed b) get-end-position))
  (define s (send (ed b) get-start-position))
  (ins! b e right)
  (ins! b s left))
;; An edit made by an inner command only.
(define-command (rp-outer) #:help "Test." (set! ran (cons 'outer ran)) (run-command 'toggle-bold))
;; Changes nothing in the document.
(define-command (rp-nothing) #:help "Test." (set! ran (cons 'nothing ran)))
;; Edits, then is cancelled by an inner command it runs.
(define-command (rp-cancels) #:help "Test."
  (ins! (current-buffer) (buffer-length (current-buffer)) "!") (cancel-command!))
(define rp-off? #f)
(define-command (rp-switchable) #:help "Test." #:when (lambda () (not rp-off?)) (ins! (current-buffer) 0 "+"))

;; ---- the step -----------------------------------------------------------------------------------

(test-case "Bold, then Repeat on a new selection, applies Bold again"
  (define b (note "one two three"))
  (sel! b 0 3)
  (run-command 'toggle-bold)
  (check-equal? (text b) "**one** two three")
  (check-equal? (repeat-step) 'toggle-bold)
  (check-true (repeat-on?))
  (sel! b 12 17)                                    ; "three"
  (repeat!)
  (check-equal? (text b) "**one** two **three**")
  (check-equal? (repeat-step) 'toggle-bold "the command Repeat ran is the step again")
  (check-true (repeat-on?) "Repeat keeps the document's new version: it applies again"))

(test-case "Bold, then Shift-Option-Right (a motion that extends the selection), then Repeat gives Bold"
  (define b (note "alpha beta gamma"))
  (sel! b 0 5)
  (run-command 'toggle-bold)                        ; "**alpha**", selection on "alpha"
  (sel! b 15)                                       ; before "gamma"
  (check-true (dispatch-key-event b (key-press 'right #:word-mod #t #:shift #t)))
  (check-equal? (last-command-run) '(extend-selection word-right) "the key ran the motion, extending")
  (check-equal? (repeat-step) 'toggle-bold "a motion does not change the document, so it is not the step")
  (repeat!)
  (check-equal? (text b) "**alpha** beta **gamma**"))

(test-case "a tab switch between: Repeat applies in the other note, while the first is unchanged"
  (define a (note "first note" #:name "a.md"))
  (sel! a 0 5)
  (run-command 'toggle-bold)
  (define b (note "second note" #:name "b.md"))
  (set-current-buffer! a)
  (run-command 'next-tab)
  (check-not-eq? (current-buffer) a "Next Tab moved to another tab")
  (set-current-buffer! b)
  (check-equal? (repeat-step) 'toggle-bold "a tab switch is not the step")
  (sel! b 0 6)
  (repeat!)
  (check-equal? (text b) "**second** note")
  ;; now the step's document is b: typing in a does not turn Repeat off any more
  (ins! a 0 "x")
  (check-true (repeat-on?) "after Repeat, the step follows the document it changed"))

(test-case "Save between does not change the step"
  (define dir (make-temporary-file "repeat-~a" 'directory))
  (define p (build-path dir "saved.md"))
  (display-to-file "save me later" p)
  (define b (open-file! p))
  (set-current-buffer! b)
  (sel! b 0 4)
  (run-command 'toggle-bold)
  (check-true (send (ed b) is-modified?))
  (run-command 'save)
  (check-false (send (ed b) is-modified?) "it was saved")
  (check-equal? (file->string p) "**save** me later")
  (check-equal? (repeat-step) 'toggle-bold)
  (check-true (repeat-on?) "Save does not move the document's version")
  (sel! b 12 17)
  (repeat!)
  (check-equal? (text b) "**save** me **later**")
  (delete-directory/files dir))

(test-case "a command with values repeats with the same values, asking nothing"
  (define b (note "middle"))
  (sel! b 0 6)
  (run-command 'rp-around "[" "]")
  (check-equal? (text b) "[middle]")
  (check-equal? (repeat-step) '(run rp-around "[" "]"))
  (ran!)
  (sel! b 0 0)
  (repeat!)                                         ; current-answers is empty: asking would fail
  (check-equal? (ran!) '(("[" "]")))
  (check-equal? (text b) "[][middle]"))

;; ---- what turns it off, and what is never the step --------------------------------------------------

(test-case "typing after the command turns Repeat off, and its body changes nothing"
  (define b (note "plain words"))
  (sel! b 0 5)
  (run-command 'toggle-bold)
  (check-true (repeat-on?))
  (ins! b (buffer-length b) "x")            ; an edit no command made
  (check-false (repeat-on?))
  (define before (text b))
  (repeat!)
  (check-equal? (text b) before "the body checks too, and says why"))

(test-case "Undo after the command turns Repeat off; Repeat, Undo and Redo are never the step"
  (define b (note "undo this"))
  (sel! b 0 4)
  (run-command 'toggle-bold)
  (run-command 'undo)
  (check-equal? (text b) "undo this")
  (check-false (repeat-on?) "Undo moved the version")
  (check-equal? (repeat-step) 'toggle-bold "Undo is not the step")
  (run-command 'redo)
  (check-equal? (repeat-step) 'toggle-bold "nor is Redo")
  (check-false (repeat-on?))
  (check-true (excluded-from-recording? 'repeat) "Repeat is declined, so the command it runs is the step"))

(test-case "Undo picked in the palette is not the step either"
  (define b (note "palette undo"))
  (sel! b 0 7)
  (run-command 'toggle-bold)
  (call-with-answers '(undo) (lambda () (run-command 'command-palette)))
  (check-equal? (text b) "palette undo")
  (check-equal? (repeat-step) 'toggle-bold)
  (check-false (repeat-on?)))

(test-case "Bold picked in the palette, or in the Keyboard Shortcuts list, is the step"
  (define b (note "from the palette"))
  (sel! b 0 4)
  (run-command 'rp-around "<" ">")
  (check-equal? (text b) "<from> the palette")
  (sel! b 7 10)                                     ; "the"
  (call-with-answers '(toggle-bold) (lambda () (run-command 'command-palette)))
  (check-equal? (text b) "<from> **the** palette")
  (check-equal? (repeat-step) 'toggle-bold "the command picked, never the palette")
  (run-command 'rp-around "<" ">")
  (check-equal? (repeat-step) '(run rp-around "<" ">"))
  (check-equal? (text b) "<from> **<the>** palette")
  (sel! b 17 24)                                    ; "palette"
  (call-with-answers '(toggle-bold) (lambda () (run-command 'show-cheat-sheet)))
  (check-equal? (text b) "<from> **<the>** **palette**")
  (check-equal? (repeat-step) 'toggle-bold "the command picked in the list, not the list"))

(test-case "a command that changes nothing in the document is not the step"
  (define b (note "nothing here"))
  (sel! b 0 7)
  (run-command 'toggle-bold)
  (run-command 'rp-nothing)
  (check-equal? (repeat-step) 'toggle-bold))

(test-case "a cancelled command leaves the step as it was"
  (define b (note "cancel"))
  (sel! b 0 6)
  (run-command 'toggle-bold)
  ;; cancelled while asked: nothing runs
  (call-with-answers '(#f) (lambda () (run-command 'rp-around)))
  (check-equal? (repeat-step) 'toggle-bold)
  ;; cancelled after it edited: not kept (and the edit is another edit, so Repeat is off)
  (run-command 'rp-cancels)
  (check-equal? (text b) "**cancel**!")
  (check-equal? (repeat-step) 'toggle-bold "a cancelled command is never the step")
  (check-false (repeat-on?)))

(test-case "a nested command's edit counts once, as the outer command's"
  (define b (note "nested and edit"))
  (sel! b 0 6)
  (ran!)
  (run-command 'rp-outer)
  (check-equal? (text b) "**nested** and edit")
  (check-equal? (repeat-step) 'rp-outer "the outer command, not the Bold it ran")
  (sel! b 15 19)
  (repeat!)
  (check-equal? (ran!) '(outer outer))
  (check-equal? (text b) "**nested** and **edit**"))

(test-case "a restyle or a reparse of every open note is not an edit: Repeat stays on"
  (define b (note "restyle me"))
  (sel! b 0 7)
  (run-command 'toggle-bold)
  (check-true (repeat-on?))
  (run-hook 'document-styles-changed)
  (set-heading-keywords! default-heading-keywords)   ; every open note reparsed (the library's listener)
  (check-true (repeat-on?) "neither moved the note's version"))

;; ---- recording ----------------------------------------------------------------------------------

(test-case "Repeat while recording records the command it ran, with its values, and not Repeat"
  (define b (note "record it"))
  (sel! b 0 6)
  (run-command 'rp-around "(" ")")
  (run-command 'start-recording)
  (sel! b 0 0)
  (repeat!)
  (run-command 'stop-recording)
  (check-equal? (last-recording) '((run rp-around "(" ")")))
  (check-equal? (text b) "()(record) it"))

(test-case "the recorder is installed once: a step goes to the recording only between Start and Stop"
  (define b (note "abc def"))
  (run-command 'start-recording)
  (run-command 'select-all)
  (run-command 'stop-recording)
  (check-equal? (last-recording) '(select-all))
  (sel! b 0 3)
  (run-command 'toggle-bold)                        ; not recording
  (check-false (recording?))
  (check-equal? (last-recording) '(select-all) "nothing is added while not recording")
  (check-equal? (repeat-step) 'toggle-bold "the step is kept while no recording is on")
  (run-command 'start-recording)                   ; Stop, then Start again, still records
  (run-command 'line-end)
  (run-command 'stop-recording)
  (check-equal? (last-recording) '(line-end)))

;; ---- when it cannot repeat --------------------------------------------------------------------------

(test-case "the step's command unloaded (an extension's): Repeat is off and changes nothing"
  (define e (make-extension "repeat-owner"))
  (parameterize ([current-extension e])
    (define-command (rp-ext) #:help "Test." (ins! (current-buffer) 0 "#"))
    (void))
  (define b (note "extension"))
  (run-command 'rp-ext)
  (check-equal? (repeat-step) 'rp-ext)
  (check-true (repeat-on?))
  (unload-extension! e)
  (check-false (find-command 'rp-ext))
  (check-false (repeat-on?))
  (repeat!)
  (check-equal? (text b) "#extension"))

(test-case "the step's command does not apply now: Repeat is off and changes nothing"
  (define b (note "switch"))
  (set! rp-off? #f)
  (run-command 'rp-switchable)
  (check-true (repeat-on?))
  (set! rp-off? #t)
  (check-false (repeat-on?))
  (repeat!)
  (check-equal? (text b) "+switch")
  (set! rp-off? #f)
  (repeat!)
  (check-equal? (text b) "++switch"))

;; ---- the menu and the keys ------------------------------------------------------------------------

(test-case "Edit > Repeat, after Redo; F4 on both platforms, Cmd-Y on the Mac only"
  (define c (find-command 'repeat))
  (check-equal? (command-title c) "Repeat")
  (check-equal? (command-menu c) "Edit")
  (check-equal? (command-menu-order c) 12)
  (check-equal? (command-help c) "Run the last command that changed the document again, with the same choices.")
  (check-equal? (default-key-strings 'repeat 'mac) '("F4" "Mod-y"))
  (check-equal? (default-key-strings 'repeat 'windows) '("F4"))
  (check-equal? (default-key-strings 'redo 'windows) '("Ctrl-y" "Ctrl-Shift-z") "Windows keeps Ctrl-Y for Redo")
  (for ([platform '(mac windows)])
    (define owners (for/list ([c (all-commands)]
                              #:when (member "F4" (default-key-strings (command-name c) platform)))
                     (command-name c)))
    (check-equal? owners '(repeat) (format "nothing else has F4 on ~a" platform)))
  (check-equal? (for/list ([c (all-commands)]
                           #:when (member "Mod-y" (default-key-strings (command-name c) 'mac)))
                  (command-name c))
                '(repeat)))

(test-case "the keys run it: F4, and Cmd-Y on the Mac"
  (define b (note "keys and keys"))
  (sel! b 0 4)
  (run-command 'toggle-bold)
  (sel! b 13 17)
  (call-with-answers '() (lambda () (check-true (dispatch-key-event b (key-press 'f4)))))
  (check-equal? (text b) "**keys** and **keys**")
  (when (mac?)
    (define c (note "a and b"))
    (sel! c 0 1)
    (run-command 'toggle-bold)
    (sel! c 10 11)
    (call-with-answers '() (lambda () (check-true (dispatch-key-event c (key-press #\y #:mod #t)))))
    (check-equal? (text c) "**a** and **b**")))

;; ---- cost -----------------------------------------------------------------------------------------

;; BUDGET's way: the median of many rounds. The recorder runs for every top-level command a person runs;
;; it must cost under 1 µs a command more than having no recorder at all. A cheap command costs about 14 µs
;; here (its hooks: the window's refresh), so each round is paired with one without the recorder, and the
;; median of the differences is held; the recorder alone (its call and its commit) is held too.
(define-command (rp-cheap) #:help "Test." (void))
(test-case "the recorder costs under 1 µs a command"
  (note "cheap")
  (define (median l) (list-ref (sort l <) (quotient (length l) 2)))
  (define (µs-each n thunk)
    (collect-garbage 'minor)
    (define t0 (current-inexact-monotonic-milliseconds))
    (for ([i (in-range n)]) (thunk))
    (/ (* 1000.0 (- (current-inexact-monotonic-milliseconds) t0)) n))
  (define (cheap) (run-command 'rp-cheap))
  (define diffs
    (for/list ([i 31])
      (define with (µs-each 5000 cheap))
      (define without (dynamic-wind (lambda () (set-command-recorder! #f))
                                    (lambda () (µs-each 5000 cheap))
                                    (lambda () (set-command-recorder! steps-recorder))))
      (- with without)))
  (define alone (median (for/list ([i 31]) (µs-each 20000 (lambda () ((steps-recorder 'rp-cheap '())))))))
  (printf "repeat-test: the recorder adds ~a µs to a top-level command (median of 31 paired rounds); alone it takes ~a µs\n"
          (/ (round (* 1000 (median diffs))) 1000.0) (/ (round (* 1000 alone)) 1000.0))
  (check-true (< (median diffs) 1.0) (format "the recorder adds ~a µs a command" (median diffs)))
  (check-true (< alone 1.0) (format "the recorder alone takes ~a µs" alone))
  (define b (note "back"))
  (sel! b 0 4)
  (run-command 'toggle-bold)
  (check-equal? (repeat-step) 'toggle-bold "the recorder is back"))

;; ---- Enter and Tab are commands -------------------------------------------------------------------

;; Pinned as built (for the lead and the owner to decide): Enter and Tab run commands (in a note, Enter is
;; table-enter, which runs Markdown Enter outside a table), which change the document, so each becomes the step, as
;; it would in Word, where F4 after Enter adds another paragraph. Typed characters are not commands and
;; dim Repeat instead.
(test-case "Enter after Bold becomes the step, and Repeat then adds a line"
  (define b (note "bold then enter"))
  (sel! b 0 4)
  (run-command 'toggle-bold)
  (sel! b (buffer-length b))
  ;; the command Enter is bound to in a note, run as the key dispatcher runs it (input.rkt)
  (define-values (kind enter) (lookup-key (send b get-keymaps) (list (parse-key "Enter"))))
  (check-eq? kind 'command)
  (check-equal? enter 'table-enter "outside a table it runs Markdown Enter, nested")
  (run-command/safe enter)
  (check-equal? (repeat-step) 'table-enter "Enter ran a command that changed the note")
  (check-true (repeat-on?))
  (define lines (length (regexp-match* #rx"\n" (text b))))
  (repeat!)
  (check-equal? (length (regexp-match* #rx"\n" (text b))) (add1 lines) "Repeat ran Enter again"))
