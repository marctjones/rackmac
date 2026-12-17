#lang racket/base
;; The real main window, built but never shown: keys delivered to its editor canvas reach
;; the buffer's key dispatch, and find/replace behave. (The OS -> window step still needs a
;; person or CI with a display; see issue "Verify real keystrokes".)
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/class racket/gui/base racket/string racket/list racket/file
         "../rackmac/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         "../rackmac/command.rkt" "../rackmac/platform.rkt" "../rackmac/ui/layout.rkt"
         "../rackmac/library/folders.rkt" "../rackmac/library/new-note.rkt" "../rackmac/settings.rkt"
         "../rackmac/find-highlight.rkt"
         (only-in "../rackmac/buffer-caret.rkt" text-model-document))
(require (only-in "../rackmac/lang-markdown-engine.rkt"))   ; registers text-engine-markdown, read below

;; The text a test edits and reads: a plain-text tab's engine document (G2), else the tab.
(define (ed b) (or (text-model-document b) b))

;; #276: the "+" button and New Document's toolbar/menu slot now make a note, which needs a
;; Library folder to put it in.
(define lib-dir (make-temporary-file "rackmac-window-lib~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string lib-dir)))
(setting-set! 'library-folders '())
(add-library-folder-path! lib-dir)

(define f (make-main-frame))                ; hidden: show is never called
(define canvas (main-canvas))

;; A document the app makes (an engine tab, G2); #:text% for the tests of the text% canvas itself
;; (the engine's view takes its own keys).
(define (doc text [pos 0] #:text% [text%? #f])
  (define b (if text%? (new-text%-tab! "w") (new-buffer! "w")))
  (set-current-buffer! b)
  (send (ed b) insert text)
  (send (ed b) set-position pos)
  b)

(define (press code #:mod [mod? #f] #:shift [shift? #f] #:other-shift [os #f])
  (define e (new key-event% [key-code code] [shift-down shift?]
                 [meta-down (and mod? (mac?))] [control-down (and mod? (not (mac?)))]))
  (when os (send e set-other-shift-key-code os))
  (send canvas on-char e))

(test-case "the window shows the current buffer in its canvas"
  (define b (doc "hello"))
  (check-eq? (send canvas get-editor) b))

(test-case "typing through the canvas inserts text"
  (define b (doc "" #:text% #t))
  (press #\h) (press #\i)
  (check-equal? (buffer-string b) "hi"))

(test-case "a shortcut through the canvas runs its command (Mod+Shift+D duplicates the line)"
  (define b (doc "line" #:text% #t))
  (send b set-mode! 'racket-mode)             ; Duplicate Line is for code documents (its #:when)
  (define ran #f)
  (define (spy n) (set! ran n))
  (local-require "../rackmac/hook.rkt")
  (add-hook! 'before-command spy)
  (press #\D #:mod #t #:shift #t #:other-shift #\d)
  (remove-hook! 'before-command spy)
  (check-eq? ran 'duplicate-line)
  (check-equal? (buffer-string b) "line\nline"))

(test-case "Mod+Z through the canvas undoes"
  (define b (doc "" #:text% #t))
  (press #\a) (press #\b)
  (press #\z #:mod #t)
  (check-true (< (string-length (buffer-string b)) 2)))

;; ---- find and replace ------------------------------------------------------------

(define (sel b) (cons (send (ed b) get-start-position) (send (ed b) get-end-position)))

(test-case "find: next, wrap around, previous"
  (define b (doc "cat dog cat dog"))
  (set-find-options! "dog")
  (check-true (find! 'forward))
  (check-equal? (sel b) '(4 . 7))
  (find! 'forward)
  (check-equal? (sel b) '(12 . 15))
  (find! 'forward)
  (check-equal? (sel b) '(4 . 7) "wraps to the first match")
  (find! 'backward)
  (check-equal? (sel b) '(12 . 15) "backward wraps to the last"))

(test-case "find: match case"
  (define b (doc "Dog dog"))
  (set-find-options! "dog" #:match-case? #t)
  (find! 'forward)
  (check-equal? (sel b) '(4 . 7))
  (set-find-options! "dog")
  (send (ed b) set-position 0)
  (find! 'forward #:from-start? #t)
  (check-equal? (sel b) '(0 . 3) "case-insensitive by default"))

(test-case "find: not found leaves the selection alone"
  (define b (doc "abc" 1))
  (set-find-options! "zzz")
  (check-false (find! 'forward))
  (check-equal? (sel b) '(1 . 1)))

(test-case "replace all: counts, one undo step, replacement containing the query"
  (define b (doc "a-a-a"))
  (set-find-options! "a" #:replace "aa")
  (replace-all!)
  (check-equal? (buffer-string b) "aa-aa-aa" "no infinite loop when the replacement contains the query")
  (send (ed b) undo)
  (check-equal? (buffer-string b) "a-a-a" "one undo step"))

(test-case "replace current: only when the selection is a match"
  (define b (doc "one two one"))
  (set-find-options! "one" #:replace "1")
  (send (ed b) set-position 4 7)                  ; "two" selected: not a match, just moves to the next
  (replace-current!)
  (check-equal? (buffer-string b) "one two one")
  (replace-current!)                         ; now "one" at 8 is selected: replaced
  (check-equal? (buffer-string b) "one two 1"))

;; ---- find row: count, Advanced, whole word, regex, in-selection, Esc (docs/UI-DESIGN.md 7.4) --

(define (fb) (main-find-bar))
(define (fire ctl type) (send ctl command (new control-event% [event-type type])))

(test-case "find bar: typing updates the count live, colored, never 'K of N' until a step"
  (doc "cat dog cat")
  (set-find-options! "")                     ; clears query and every option from earlier tests
  (send (send (fb) get-find-field) set-value "cat")
  (fire (send (fb) get-find-field) 'text-field)
  (check-equal? (send (fb) count-text) "2 matches"))

(test-case "find bar: No matches, and an empty query shows nothing"
  (doc "abc")
  (set-find-options! "zzz")
  (check-equal? (send (fb) count-text) "No matches")
  (set-find-options! "")
  (check-equal? (send (fb) count-text) ""))

(test-case "find bar: stepping shows 'K of N', wrapping back to 1"
  (doc (string-join (make-list 12 "x") " "))  ; 12 single-character matches
  (set-find-options! "x")
  (for ([_ 3]) (find! 'forward))
  (check-equal? (send (fb) count-text) "3 of 12")
  (for ([_ 9]) (find! 'forward))              ; now at the 12th (last) match
  (check-equal? (send (fb) count-text) "12 of 12")
  (find! 'forward)
  (check-equal? (send (fb) count-text) "Wrapped · 1 of 12"))

(test-case "find bar: Whole word narrows the results"
  (doc "cat catalog cat")
  (set-find-options! "cat")
  (check-equal? (send (fb) count-text) "3 matches")
  (send (send (fb) get-word-box) set-value #t)
  (fire (send (fb) get-word-box) 'check-box)
  (check-equal? (send (fb) count-text) "2 matches"))

(test-case "find bar: Advanced discloses and hides the regex/in-selection row"
  (check-false (send (fb) advanced-shown?))
  (fire (send (fb) get-advanced-button) 'button)
  (check-true (send (fb) advanced-shown?))
  (fire (send (fb) get-advanced-button) 'button)
  (check-false (send (fb) advanced-shown?)))

(test-case "find bar: an invalid regular expression is reported, not thrown"
  (doc "abc")
  (set-find-options! "(unclosed" #:regex? #t)
  (check-equal? (send (fb) count-text) "Invalid pattern"))

(test-case "find bar: regex replace-all with a \\1 \\2 group reference, one undo step"
  (define b (doc "John Smith, Jane Doe"))
  (set-find-options! "(\\w+) (\\w+)" #:replace "\\2 \\1" #:regex? #t)
  (replace-all!)
  (check-equal? (buffer-string b) "Smith John, Doe Jane")
  (send (ed b) undo)
  (check-equal? (buffer-string b) "John Smith, Jane Doe"))

(test-case "find bar: In selection restricts matches to the selection at open time"
  (define b (doc "cat cat cat cat"))
  (send (ed b) set-position 4 7)                  ; the second "cat" only
  (show-find-bar!)
  (set-find-options! "cat" #:in-selection? #t)
  (check-equal? (send (fb) count-text) "1 match")
  (hide-find-bar!))

(test-case "find bar: Esc hides the bar and refocuses the editor"
  (doc "hello")
  (show-find-bar!)
  (define refocused #f)
  (define (spy) (set! refocused #t))
  (local-require "../rackmac/hook.rkt")
  (add-hook! 'focus-editor spy)
  (define field (send (fb) get-find-field))
  (send field on-subwindow-char field (new key-event% [key-code 'escape]))
  (remove-hook! 'focus-editor spy)
  (check-true refocused)
  (check-false (memq (fb) (send f get-children))))

(test-case "find bar: In selection survives Replace All shrinking the buffer past the old bounds"
  (define b (doc "aaa"))
  (send (ed b) set-position 0 3)                  ; the whole (and only) buffer is selected
  (show-find-bar!)
  (set-find-options! "a" #:replace "" #:in-selection? #t)
  (replace-all!)                             ; used to crash: substring past the now-empty buffer
  (check-equal? (buffer-string b) "")
  (check-equal? (send (fb) count-text) "No matches")
  (hide-find-bar!))

;; ---- find bar: highlight all matches (#109) ----------------------------------------------

(test-case "find bar: every match is highlighted, not just the one being stepped to"
  (define b (doc "cat dog cat dog cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (8 . 11) (16 . 19))
                "all three, before any Next/Previous")
  (find! 'forward)
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (8 . 11) (16 . 19))
                "stepping narrows the selection, not the highlight set")
  (hide-find-bar!))

(test-case "find bar: an empty query clears the highlights"
  (define b (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (4 . 7)))
  (set-find-options! "")
  (check-equal? (find-highlight-ranges (ed b)) '() "no query, nothing to highlight")
  (hide-find-bar!))

(test-case "find bar: No matches clears the highlights too"
  (define b (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (4 . 7)))
  (set-find-options! "zzz")
  (check-equal? (find-highlight-ranges (ed b)) '())
  (hide-find-bar!))

(test-case "find bar: closing it (Esc, or hide-find-bar!) clears the highlights"
  (define b (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (4 . 7)))
  (hide-find-bar!)
  (check-equal? (find-highlight-ranges (ed b)) '() "closed: nothing stays painted"))

(test-case "find bar: switching to another document drops the previous one's highlights"
  (define a (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed a)) '((0 . 3) (4 . 7)))
  (define b (doc "cat"))                       ; a new current buffer; the bar itself never saw this
  (set-find-options! "cat")                    ; the bar's next recompute now targets b
  (check-equal? (find-highlight-ranges (ed a)) '() "a's stale wash is dropped, not left painted forever")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3)))
  (hide-find-bar!))

(test-case "find bar: editing the document while it's open refreshes the highlights and count"
  (define b (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (send (fb) count-text) "2 matches")
  (send (ed b) insert " cat" (string-length (buffer-string b)))   ; "cat cat" -> "cat cat cat", not through the bar
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (4 . 7) (8 . 11)) "ranges recomputed, not shifted")
  (check-equal? (send (fb) count-text) "3 matches")
  (hide-find-bar!))

;; ---- tabs and layout (UI foundation) ------------------------------------------------

(define tabs (main-tabs))
(define (fresh-tabs names)
  (define bs (for/list ([n names]) (new-buffer! n)))
  (for ([b (all-buffers)] #:unless (or (memq b bs) (messages-buffer? b))) (kill-buffer! b))
  (set-current-buffer! (car bs))
  bs)

(test-case "the tab strip has close boxes, reordering and a + button, the same on both OSes"
  (for ([st '(can-close can-reorder new-button flat-portable)])
    (check-not-false (memq st tab-strip-style) (format "~a" st))))

(test-case "a tab's close box closes that document"
  (define bs (fresh-tabs '("one" "two" "three")))
  (send tabs on-close-request 1)
  (check-equal? (map (lambda (b) (send b get-name)) (visible-buffers)) '("one" "three")))

(test-case "the + button makes a new note (#276)"
  (define bs (fresh-tabs '("only")))
  (send tabs on-new-request)
  (check-equal? (length (visible-buffers)) 2)
  (check-regexp-match #rx"^Untitled [0-9]+[.]md$" (send (current-buffer) get-name))
  (check-eq? (send (current-buffer) get-mode) (if (setting-ref 'text-engine-markdown) 'markdown-engine-mode 'markdown-mode)))

(test-case "dragging tabs reorders the documents (and Go to Tab N follows)"
  (define bs (fresh-tabs '("a" "b" "c")))
  (send tabs on-reorder '(2 0 1))             ; c moved to the front
  (check-equal? (map (lambda (b) (send b get-name)) (visible-buffers)) '("c" "a" "b"))
  (check-equal? (send tabs get-item-label 0) "c" "the strip shows the new order")
  (run-command 'go-to-tab-1)
  (check-equal? (send (current-buffer) get-name) "c"))

(test-case "closing a modified document from its tab asks first"
  (define bs (fresh-tabs '("keep" "other")))
  (send (ed (car bs)) insert "unsaved")
  (parameterize ([confirm-save-changes (lambda (b) 'cancel)])
    (send tabs on-close-request 0))
  (check-equal? (length (visible-buffers)) 2 "Cancel keeps it open")
  (parameterize ([confirm-save-changes (lambda (b) 'discard)])
    (send tabs on-close-request 0))
  (check-equal? (map (lambda (b) (send b get-name)) (visible-buffers)) '("other") "Don't Save closes it"))

(test-case "code has comfortable margins; prose sits centered on a page"
  ;; The window is never shown, so it is laid out only when asked. With the find row's native
  ;; controls, something in the earlier tests laid it out; with Rackmac's own (TEXT-ENGINE-DESIGN
  ;; §8, the chrome, step 2) the canvas is still 13 px wide here, so lay it out first.
  (define b (doc "(define x 1)" #:text% #t))
  (send f reflow-container)                   ; after: the canvas is back where an engine tab's view was
  (send b set-mode! 'racket-mode)
  (check-equal? (send canvas horizontal-inset) 16)
  (check-equal? (send canvas vertical-inset) 12)
  (send b set-mode! 'text-mode)
  (define-values (cw ch) (send canvas get-client-size))
  (check-equal? (send canvas horizontal-inset) (centered-inset cw (send b measure-width)) "centered at the measure")
  (check-true (> (send canvas horizontal-inset) 16) "the window is wider than the measure")
  (check-equal? (send canvas vertical-inset) prose-inset-y))

(test-case "prose wraps at a readable measure, code does not wrap"
  (define b (doc "some prose" #:text% #t))
  (send b set-mode! 'text-mode)
  (define w (send b measure-width))
  (check-true (and (real? w) (> w 200)) "80 columns of the editor font")
  (send b set-max-width 100000)             ; as if the window were very wide
  (send b on-display-size)
  (check-true (<= (send b get-max-width) w) "clamped to the measure")
  (send b set-mode! 'racket-mode)
  (check-false (send b auto-wrap))
  (check-false (send b measure-width) "no measure for code"))
