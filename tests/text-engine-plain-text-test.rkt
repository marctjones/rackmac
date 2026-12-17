#lang racket/base
;; Plain text in the new text engine (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3; rackmac/lang-plain-text.rkt,
;; rackmac/text-engine/): with the preference on, a plain-text file opens in the engine's Language
;; through open-file!, in the real, hidden main window; the tab holds no copy of the text; the readers of
;; a tab's text (word count, the status bar's line and column, a panel's reader, buffer-string) read the
;; engine's state; edits, Undo, Save, Save As, reloading, a backup restored, closing and reopening keep
;; every byte. The view's own editing (the mouse, Shift and Option motion, the clipboard, Undo and Redo,
;; a sideways scroll when unwrapped, a light or dark change) is driven through its handlers, never by a
;; keystroke to the window. With the preference off, plain text opens in text% as always.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/file racket/string racket/system racket/port
         racket/runtime-path
         "../rackmac/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt"
         "../rackmac/settings.rkt" "../rackmac/document-view.rkt" "../rackmac/document.rkt"
         "../rackmac/buffer-caret.rkt" "../rackmac/text-first.rkt"
         "../rackmac/status-defaults.rkt" "../rackmac/status.rkt" "../rackmac/hook.rkt"
         "../rackmac/modes.rkt" "../rackmac/md-view.rkt"           ; markdown-mode, for Save As .md
         "../rackmac/lang-plain-text.rkt"
         (only-in "../rackmac/session.rkt" save-session! load-session restore-session!)
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt"
         (only-in "../rackmac/document-kind.rkt" active-kind text-document?)
         (only-in "../rackmac/ui/tokens.rkt" set-appearance! current-appearance)
         "../rackmac-text/main.rkt")

(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "text-engine-~a" 'directory))
(define (write-file! name content)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (if (bytes? content) (write-bytes content o) (write-string content o))) #:exists 'truncate)
  p)
(define (open! p) (let ([b (open-file! p)]) (set-current-buffer! b) (pump) b))
(define (engine-on! on?) (setting-set! 'text-engine-plain-text on? #:save? #f))
(define (save! b) (check-true (save-buffer! b)) (pump))
(define (doc-of b) (engine-document-of b))
(define (type! d str) (send d insert str))
(define (key-event code #:shift [shift #f] #:cmd [cmd #f] #:alt [alt #f])
  (new key-event% [key-code code] [shift-down shift] [meta-down cmd] [alt-down alt]))

(engine-on! #t)

;; ---- opening, and the tab with no copy --------------------------------------------------------

(test-case "a plain-text file opens in the engine's Language, and the tab holds no copy of its text"
  (define b (open! (write-file! "letter.txt" "Dear Sir,\nThank you for your letter.\n")))
  (check-eq? (send b get-mode) plain-text-engine-mode-name)
  (define d (current-document))
  (check-true (is-a? d engine-document%))
  (check-true (is-a? d text-model<%>))
  (check-eq? (main-document-view) (send d current-view) "the window shows the engine's view")
  (check-true (is-a? (main-document-view) text-view%))
  (check-equal? (send (main-tabs) get-children) (list (main-document-view)))
  (check-equal? (send b last-position) 0 "the tab's text% is empty: no mirror")
  (check-true (send b is-locked?))
  (check-equal? (buffer-text b) "Dear Sir,\nThank you for your letter.\n")
  (check-equal? (buffer-string b) "Dear Sir,\nThank you for your letter.\n")
  (check-false (send b is-modified?))
  (check-eq? (active-kind) 'text)
  (check-true (text-document?) "it claims `text`: the seam works on it (tests/text-engine-seam-test.rkt)")
  (kill-buffer! b))

(test-case "the readers of a tab's text read the state: word count, line and column, a panel's reader"
  (define p (write-file! "count.txt" "one two three\nfour five\n"))
  (define b (open! p))
  (define d (doc-of b))
  (check-equal? (word-count b) 5)
  (check-equal? (word-count-text b) "5 words, 24 characters, 3 lines")
  (send d set-position 18)
  (check-equal? (buffer-selection-or-false b) '(18 . 18))
  (check-equal? (call-with-values (lambda () (buffer-line+column b 18)) list) '(2 5))
  (type! d " six")
  (check-equal? (word-count b) 6 "the count follows an edit ('text-changed runs for the tab)")
  (check-equal? (text-first-read p) "one two three\nfour six five\n" "an open tab is read, not the file")
  (send d set-position 0 3)
  (check-equal? (selection-string b) "one")
  (check-equal? (word-count-text b) "Selection: 1 word, 3 characters, 1 line")
  (send d set-modified #f)
  (kill-buffer! b))

(test-case "with the preference off, plain text opens in text% as always"
  (engine-on! #f)
  (define b (open! (write-file! "off.txt" "plain\n")))
  (check-eq? (send b get-mode) 'text-mode)
  (check-eq? (current-document) b)
  (check-equal? (send b get-text) "plain\n")
  (kill-buffer! b)
  (engine-on! #t))

(test-case "only plain text is taken: Markdown, code and binary files keep their Languages"
  (define md (open! (write-file! "note.md" "# Title\n")))
  (check-eq? (send md get-mode)
             (if (setting-ref 'text-engine-markdown) 'markdown-engine-mode 'markdown-mode)
             "plain text's claimer leaves it; Markdown's own setting decides")
  (kill-buffer! md)
  (define bin (open! (write-file! "data.txt" (bytes 0 1 2 3 255 0))))
  (check-eq? (send bin get-mode) 'text-mode "a binary file opens read-only in text%, as before")
  (check-true (and (send bin read-only-reason) #t))
  (kill-buffer! bin))

;; ---- editing, saving, reopening --------------------------------------------------------------

(test-case "open, edit, save, close and reopen: no text lost"
  (define p (write-file! "draft.txt" "First line\nSecond line"))
  (define b (open! p))
  (define d (doc-of b))
  (send d set-position 10)
  (type! d ", amended")
  (check-true (send b is-modified?) "an edit marks the tab")
  (check-true (send d is-modified?))
  (save! b)
  (check-false (send b is-modified?))
  (check-equal? (file->string p) "First line, amended\nSecond line")
  (kill-buffer! b)
  (define b2 (open! p))
  (check-eq? (send b2 get-mode) plain-text-engine-mode-name)
  (check-equal? (buffer-text b2) "First line, amended\nSecond line")
  (kill-buffer! b2))

(test-case "encodings and line endings come back byte for byte, edited or not"
  (for ([bs (list #"crlf one\r\ncrlf two\r\n"
                  #"\357\273\277with a BOM\n"
                  (bytes-append #"caf" (bytes #xE9) #"\n")          ; Latin-1
                  #"no final newline"
                  #"")]
        [i (in-naturals)])
    (define p (write-file! (format "enc~a.txt" i) bs))
    (define b (open! p))
    (check-eq? (send b get-mode) plain-text-engine-mode-name (format "~s opens in the engine" bs))
    (check-equal? (send b file-bytes) bs (format "~s unedited" bs))
    (define d (doc-of b))
    (send d set-position (send d text-length))
    (type! d "+")
    (send d delete)                                   ; back to the text as read
    (save! b)
    (check-equal? (file->bytes p) bs (format "~s saved after an edit undone by hand" bs))
    (kill-buffer! b)))

(test-case "undo back to the saved text clears the modified mark; redo sets it again"
  (define p (write-file! "undo.txt" "abc"))
  (define b (open! p))
  (define d (doc-of b))
  (send d set-position 3)
  (type! d "d")
  (check-true (send b is-modified?))
  (run-command 'undo)
  (check-equal? (buffer-text b) "abc")
  (check-false (send b is-modified?) "at the saved step again")
  (run-command 'redo)
  (check-equal? (buffer-text b) "abcd")
  (check-true (send b is-modified?))
  (save! b)
  (check-equal? (file->string p) "abcd")
  (kill-buffer! b))

(test-case "a read-only tab refuses edits, and nothing changes"
  (define b (open! (write-file! "ro.txt" "locked")))
  (define d (doc-of b))
  (send b set-read-only! "This file is read-only.")
  (type! d "x")
  (check-equal? (buffer-text b) "locked")
  (check-false (send b is-modified?))
  (check-false (send d can-do-edit-operation? 'paste))
  (check-false (send d can-do-edit-operation? 'copy) "nothing selected: nothing to copy")
  (send d set-position 0 3)
  (check-true (send d can-do-edit-operation? 'copy) "read-only, yet the selection can be copied")
  (check-false (send d can-do-edit-operation? 'cut))
  (kill-buffer! b))

(test-case "Save As under a name another Language claims puts the text into text%, losing nothing"
  (define p (write-file! "to-md.txt" "# Heading\nbody\n"))
  (define b (open! p))
  (define d (doc-of b))
  (send d set-position 14)
  (type! d " more")
  (define p2 (build-path dir "to-md.md"))
  (parameterize ([choose-save-path (lambda (b dir) p2)]) (run-command 'save-as))
  (pump)
  (check-equal? (file->string p2) "# Heading\nbody more\n")
  (check-eq? (send b get-mode) 'markdown-mode)
  (check-eq? (current-document) b "the document went; the tab is text% again")
  (check-equal? (send b get-text) "# Heading\nbody more\n")
  (check-false (send b is-locked?))
  (check-false (send b is-modified?))
  (check-false (is-a? (main-document-view) text-view%) "the canvas is back in the view's place")
  (kill-buffer! b))

(test-case "choosing another Language for the tab keeps its unsaved text"
  (define b (open! (write-file! "lang.txt" "kept")))
  (define d (doc-of b))
  (send d set-position 4)
  (type! d " text")
  (send b set-mode! 'racket-mode)                 ; Plain Text itself keeps the tab in the engine (G2)
  (check-equal? (send b get-text) "kept text")
  (check-true (send b is-modified?) "still unsaved")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "reloading from disk and restoring a backup go through the codec again"
  (define p (write-file! "reload.txt" "before"))
  (define b (open! p))
  (define d1 (doc-of b))
  (write-file! "reload.txt" "after")
  (check-true (reload-buffer! b))
  (pump)
  (define d2 (doc-of b))
  (check-not-eq? d2 d1 "a new document")
  (check-equal? (buffer-text b) "after")
  (check-eq? (send d2 current-view) (main-document-view) "the window shows the new document's view")
  ;; a backup: what recovery.rkt keeps and restores
  (type! d2 "!")
  (define backup (send b backup-contents))
  (check-equal? backup #"!after")
  (send b restore-backup! backup)
  (send b set-modified #t)
  (check-equal? (buffer-text b) "!after")
  (check-true (send (doc-of b) is-modified?) "a restored backup is unsaved")
  (save! b)
  (check-equal? (file->string p) "!after")
  (kill-buffer! b))

(test-case "session restore puts the caret back in a tab of the new engine"
  (define p (write-file! "session.txt" "0123456789"))
  (define b (open! p))
  (send (doc-of b) set-position 7)
  (save-session!)
  (define-values (entries active folders) (load-session))
  (check-equal? (assoc (path->string (simplify-path p)) entries) (list (path->string (simplify-path p)) 7))
  (kill-buffer! b)
  (restore-session!)
  (define b2 (find-buffer-by-path (simplify-path p)))
  (check-equal? (buffer-selection-or-false b2) '(7 . 7))
  (kill-buffer! b2))

(test-case "typing straight after Save is unsaved, though it joins the step that was saved"
  (define p (write-file! "quick.txt" ""))
  (define b (open! p))
  (define v (send (doc-of b) current-view))
  (send v insert-string! "a")
  (save! b)
  (check-false (send b is-modified?))
  (send v insert-string! "b")                     ; within 500 ms: the same undo step as "a"
  (check-true (send b is-modified?) "the tab is unsaved again")
  (check-true (send (doc-of b) is-modified?))
  (save! b)
  (check-equal? (file->string p) "ab")
  (check-false (send b is-modified?))
  (kill-buffer! b))

(test-case "the chrome over an engine tab: every command's state, every status segment, a key through the frame"
  (define b (open! (write-file! "chrome.txt" "some words here\nline two\n")))
  (define d (doc-of b))
  (send d set-position 3 9)
  (define errors '())
  (parameterize ([error-reporter (lambda (who e) (set! errors (cons (list who (if (exn? e) (exn-message e) e)) errors)))])
    (for ([c (in-list (all-commands))])
      (command-enabled? c)
      (command-checked? c))
    (for ([sg (in-list (status-segments))])
      (with-handlers ([exn:fail? (lambda (e) (set! errors (cons (list (status-segment-name sg) (exn-message e)) errors)))])
        ((status-segment-thunk sg))))
    (run-hook 'current-buffer-changed b)          ; the menus, toolbar and status bar rebuild for the tab
    (pump))
  (check-equal? errors '() "nothing raised or was reported")
  ;; a key as racket/gui delivers it: the frame first, then the canvas if the frame did not take it
  (define v (send d current-view))
  (send d set-position 0)
  (define ev (key-event #\Z))
  (unless (send (main-frame) on-subwindow-char v ev) (send v on-char ev))
  (pump)
  (check-equal? (buffer-text b) "Zsome words here\nline two\n" "typed once")
  (define undo-ev (key-event #\z #:cmd #t))
  (unless (send (main-frame) on-subwindow-char v undo-ev) (send v on-char undo-ev))
  (pump)
  (check-equal? (buffer-text b) "some words here\nline two\n" "⌘Z undid it once, not twice")
  (kill-buffer! b))

(test-case "Find selects the next match and Replace All replaces through the document"
  (define b (open! (write-file! "find.txt" "hello world, wide world\n")))
  (define d (doc-of b))
  (set-find-options! "world" #:replace "there")
  (find! 'forward #:from-start? #t)
  (pump)
  (check-equal? (send d text-selection) '(6 . 11))
  (replace-all!)
  (pump)
  (check-equal? (buffer-text b) "hello there, wide there\n")
  (hide-find-bar!)
  (send d set-modified #f)
  (kill-buffer! b))

;; ---- the view's own editing -------------------------------------------------------------------

(define (fresh-view text #:wrap? [wrap? #t] #:size [size (cons 600 300)])
  (define d (make-shared-doc (string->state text)))
  (define fr (new frame% [label "t"]))
  (values d (new text-view% [parent fr] [doc d] [prose? wrap?] [wrap? #f] [fixed-size size])))
(define (sel v) (call-with-values (lambda () (send v get-selection)) list))
(define (text-of d) (editor-state-string (shared-doc-state d)))

(test-case "Shift extends the selection; Option moves by word; Command by line"
  (define-values (d v) (fresh-view "The quick brown fox\njumps"))
  (send v set-caret! 4)
  (send v handle-key-event! (key-event 'right #:shift #t))
  (check-equal? (sel v) '(4 5))
  (send v handle-key-event! (key-event 'right #:shift #t #:alt #t))
  (check-equal? (sel v) '(4 9) "to the end of the word")
  (send v handle-key-event! (key-event 'left))
  (check-equal? (sel v) '(4 4) "Left collapses to the selection's start")
  (send v handle-key-event! (key-event 'right #:cmd #t))
  (check-equal? (sel v) '(19 19) "Command-Right: the end of the line")
  (send v handle-key-event! (key-event 'left #:alt #t))
  (check-equal? (sel v) '(16 16))
  (send v handle-key-event! (key-event #\backspace #:alt #t))
  (check-equal? (text-of d) "The quick fox\njumps" "Option-Delete deletes the word before the caret")
  (send v handle-key-event! (key-event 'down #:cmd #t #:shift #t))
  (check-equal? (sel v) (list 10 (string-length "The quick fox\njumps")) "Command-Shift-Down: to the end"))

(test-case "the mouse: a click places the caret, a drag selects, a double click a word"
  (define-values (d v) (fresh-view "alpha beta gamma\nsecond line"))
  (define (mouse type x y #:shift [shift #f])
    (send v on-event (new mouse-event% [event-type type] [x x] [y y] [left-down (memq type '(left-down motion))]
                          [shift-down shift])))
  (define-values (x0 y0) (values 0 0))
  ;; positions of characters, from the view's own geometry
  (define p-a (send v position-at 2000 20))           ; far right of row 1: its end
  (check-equal? p-a 16)
  (mouse 'left-down 0 20) (mouse 'left-up 0 20)
  (check-equal? (sel v) '(0 0))
  (sleep 0.45)                                        ; not a double click
  (mouse 'left-down 0 20)
  (mouse 'motion 2000 20)
  (mouse 'left-up 2000 20)
  (check-equal? (sel v) '(0 16) "a drag across the first row")
  (sleep 0.45)
  (define x-beta (let loop ([x 0]) (if (>= (send v position-at x 20) 8) x (loop (add1 x)))))
  (mouse 'left-down x-beta 20) (mouse 'left-up x-beta 20)
  (mouse 'left-down x-beta 20) (mouse 'left-up x-beta 20)
  (check-equal? (sel v) '(6 10) "a double click selects \"beta\"")
  (sleep 0.45)
  (mouse 'left-down 0 20) (mouse 'left-up 0 20)
  (mouse 'left-down 2000 45 #:shift #t)
  (check-equal? (sel v) (list 0 (string-length "alpha beta gamma\nsecond line")) "Shift-click extends"))

(test-case "the clipboard: copy, cut and paste through the view's parameters"
  (define clip "")
  (parameterize ([view-clipboard-writer (lambda (s t) (set! clip s))]
                 [view-clipboard-reader (lambda () clip)])
    (define-values (d v) (fresh-view "copy this text"))
    (send v set-selection! 5 9)
    (check-equal? (send v copy!) "this")
    (check-equal? clip "this")
    (send v cut!)
    (check-equal? (text-of d) "copy  text")
    (send v set-caret! (string-length "copy  text"))
    (send v paste!)
    (check-equal? (text-of d) "copy  textthis")
    (set! clip "a\r\nb")
    (send v paste!)
    (check-equal? (text-of d) "copy  textthisa\nb" "a pasted CRLF becomes a line break")))

(test-case "undo and redo through the state's history; quick typing is one step"
  (define-values (d v) (fresh-view ""))
  (for ([c "hello"]) (send v handle-key! c))
  (send v handle-key! #\return)
  (check-equal? (text-of d) "hello\n")
  (check-true (send v undo!))
  (check-equal? (text-of d) "" "typing within 500 ms is one undo step")
  (check-true (send v redo!))
  (check-equal? (text-of d) "hello\n")
  (check-equal? (sel v) '(6 6) "the caret where the step left it")
  (send v undo!)
  (check-false (send v undo!) "nothing more to undo"))

(test-case "Command keys the view does not take go to the app's commands (Undo through the keymap)"
  (define b (open! (write-file! "keys.txt" "abc")))
  (define d (doc-of b))
  (define v (send d current-view))
  (send v set-caret! 3)
  (send v handle-key-event! (key-event #\x))
  (check-equal? (buffer-text b) "abcx")
  (check-true (send v handle-key-event! (key-event #\z #:cmd #t)) "⌘Z is bound")
  (pump)
  (check-equal? (buffer-text b) "abc" "Undo ran through the command")
  (check-false (send b is-modified?))
  (kill-buffer! b))

(test-case "unwrapped, the view scrolls sideways to keep the caret in sight, and back"
  (define long (string-append (make-string 400 #\x) " end"))
  (define-values (d v) (fresh-view long #:wrap? #f #:size (cons 300 200)))
  (check-equal? (send v get-left) 0)
  (send v handle-key! 'end)
  (check-true (> (send v get-left) 0) "scrolled right to the caret")
  (send v render-frame 300 200 1.0)
  (check-eq? (send v last-frame-kind) 'whole)
  (send v handle-key! 'home)
  (check-equal? (send v get-left) 0 "and back to the start")
  (send v scroll-x-by! 50)
  (check-equal? (send v get-left) 50 "the trackpad's sideways scroll")
  (send v scroll-x-by! -500)
  (check-equal? (send v get-left) 0 "never before the start"))

(test-case "a wrapped view does not scroll sideways"
  (define-values (d v) (fresh-view (make-string 400 #\x) #:wrap? #t #:size (cons 300 200)))
  (send v handle-key! 'end)
  (check-equal? (send v get-left) 0)
  (send v scroll-x-by! 50)
  (check-equal? (send v get-left) 0))

(test-case "a light or dark change draws the next frame whole, in the new colors"
  (define-values (d v) (fresh-view "colors"))
  (send v render-frame 600 300 1.0)
  (send v set-caret! 3)
  (send v render-frame 600 300 1.0)
  (check-true (exact-integer? (send v last-frame-kind)) "a caret move draws only its row")
  (define was current-appearance)
  (set-appearance! (if (eq? was 'dark) 'light 'dark))
  (send v appearance-changed!)
  (send v render-frame 600 300 1.0)
  (check-eq? (send v last-frame-kind) 'whole)
  (set-appearance! was))

(test-case "the document's view follows the app's 'theme-changed hook, and lets go when the tab closes"
  (define b (open! (write-file! "theme.txt" "x")))
  (define d (doc-of b))
  (define v (send d current-view))
  (check-true (is-a? v text-view%))
  (kill-buffer! b)
  (pump)
  (check-false (send d current-view) "released when the tab closed")
  (check-false (memq v (shared-doc-views (send d get-shared-doc))) "and no longer follows the state"))

(define-runtime-path lang-plain-text-module "../rackmac/lang-plain-text.rkt")
(define-runtime-path settings-module "../rackmac/settings.rkt")
(test-case "the engine is the default for plain text; RACKMAC_TEXT_ENGINE=0 turns it off (tools/sweep.rkt --text%)"
  (define (default-with v)
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RACKMAC_TEXT_ENGINE" (and v (string->bytes/utf-8 v)))
    (parameterize ([current-environment-variables env])
      (string-trim
       (with-output-to-string
         (lambda ()
           (system* (find-executable-path "racket") "-e"
                    (format "(require (file ~s) (file ~s)) (display (setting-ref 'text-engine-plain-text))"
                            (path->string lang-plain-text-module) (path->string settings-module))))))))
  (check-equal? (default-with #f) "#t")
  (check-equal? (default-with "0") "#f")
  (check-equal? (default-with "1") "#t"))
