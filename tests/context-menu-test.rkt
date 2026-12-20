#lang racket/base
;; The context-item registry (grouping, per-Language items, unloading with extensions), the
;; popup builder (items, separators, enabled states -- built, never shown), word selection
;; under a right-click outside the selection (RM-058), the tab context menu's commands
;; (RM-071), menu on-demand enabling (RM-065) and double/triple click (RM-069).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require rackunit racket/class racket/gui/base racket/list racket/file
         "../rackmac/context-menu.rkt" "../rackmac/ext/base/context-defaults.rkt" "../rackmac/owner.rkt"
         "../rackmac/mode.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/ext/find/find-bar.rkt" "../rackmac/editor.rkt"
         "../rackmac/command.rkt" "../rackmac/hook.rkt" "../rackmac/platform.rkt"
         "../rackmac/frame.rkt" "../rackmac/ui/context-menu.rkt"
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")        ; markdown-mode, as app.rkt loads it
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? buffer-selection set-buffer-selection! insert-text
                  buffer-substring)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/text-engine/view.rkt" text-view%))

(define (names groups) (map (lambda (g) (map context-item-command g)) groups))

;; ---- registry ------------------------------------------------------------------------

(test-case "default editor context menu: clipboard, select all, find; no Language items for plain text"
  (check-equal? (names (context-items-for 'text-mode))
                '((cut copy paste) (select-all) (find))))

(test-case "Racket documents add Run Selection and Toggle Comment; Markdown adds neither"
  (check-equal? (names (context-items-for 'racket-mode))
                '((cut copy paste) (select-all) (find) (run-selection toggle-comment)))
  (check-equal? (names (context-items-for 'markdown-mode))
                '((cut copy paste) (select-all) (find))))

(test-case "Toggle Comment is for any code Language, via prog-mode inheritance"
  (register-mode! 'ctx-child-mode #:parent 'prog-mode)
  (check-equal? (context-item-command (last (last (context-items-for 'ctx-child-mode)))) 'toggle-comment))

(test-case "adding the same command twice (for the same mode) does not duplicate it"
  (define ext (make-extension "ctx"))
  (parameterize ([current-extension ext])
    (add-context-item! 'zoom-in #:group 'ctx-view)
    (add-context-item! 'zoom-in #:group 'ctx-view))
  (check-equal? (count (lambda (i) (eq? (context-item-command i) 'zoom-in)) (context-items)) 1)
  (unload-extension! ext))

(test-case "items an extension adds or removes are restored when it unloads"
  (define before (context-items))
  (define ext (make-extension "ctx"))
  (parameterize ([current-extension ext])
    (add-context-item! 'zoom-in #:group 'ctx-view)
    (remove-context-item! 'find))
  (check-false (member '(find) (names (context-items-for 'text-mode))))
  (unload-extension! ext)
  (check-equal? (context-items) before))

(test-case "'context-menu-changed fires when an item is added or removed"
  (define fired 0)
  (define (spy) (set! fired (add1 fired)))
  (add-hook! 'context-menu-changed spy)
  (add-context-item! 'zoom-out #:group 'ctx-scratch)
  (remove-context-item! 'zoom-out #:mode #f)
  (remove-hook! 'context-menu-changed spy)
  (check-equal? fired 2))

;; ---- the popup builder: built, never shown --------------------------------------------

(define (labels menu)
  (for/list ([i (send menu get-items)] #:unless (is-a? i separator-menu-item%)) (send i get-label)))
(define (separators menu) (map (lambda (i) (is-a? i separator-menu-item%)) (send menu get-items)))
(define (enabled-map menu)
  (for/list ([i (send menu get-items)] #:unless (is-a? i separator-menu-item%))
    (send i is-enabled?)))

(test-case "build-popup-menu adds a separator between groups, none inside one"
  (define menu (build-popup-menu '((cut copy paste) (select-all))))
  (check-equal? (separators menu) '(#f #f #f #t #f)))

(test-case "build-popup-menu labels items with the command title (and shortcut, if any)"
  (define menu (build-popup-menu '((select-all))))
  (check-regexp-match #rx"^Select All" (car (labels menu))))

(test-case "empty groups contribute nothing, not even a stray separator"
  (define menu (build-popup-menu '(() (select-all) ())))
  (check-equal? (length (send menu get-items)) 1))

(test-case "a popup item runs its command"
  (define b (new-buffer! "ctx-run" #:text "hello"))   ; an engine tab, as the app makes (G2)
  (check-true (text-engine-buffer? b))
  (set-current-buffer! b)
  (define menu (build-popup-menu '((select-all))))
  (send (car (send menu get-items)) command (new control-event% [event-type 'menu]))
  (check-equal? (call-with-values (lambda () (buffer-selection b)) list) '(0 5)))

(test-case "enabled states: a text document with no selection dims Cut/Copy/Paste-needing items"
  (define b (new-buffer! "ctx-enable" #:text "some text"))
  (set-current-buffer! b)
  (run-hook 'status-changed)
  (define menu (build-popup-menu (editor-menu-groups (send b get-mode))))
  ;; order: Cut Copy Paste | Select All | Find
  (check-equal? (enabled-map menu) (list #f #f #t #t #t) "Cut/Copy dim, Paste depends on the clipboard, Select All and Find always apply"))

(test-case "enabled states: with a selection, Cut and Copy light up"
  (define b (new-buffer! "ctx-enable-sel" #:text "some text"))
  (set-current-buffer! b)
  (set-buffer-selection! 0 4 b)
  (run-hook 'status-changed)
  (define menu (build-popup-menu (editor-menu-groups (send b get-mode))))
  (check-equal? (take (enabled-map menu) 2) (list #t #t)))

;; An engine tab shown in the (hidden) main window, and the view that draws it.
(define main-window (make-main-frame))            ; hidden: show is never called
(define (shown-tab! name text #:mode [mode 'text-mode])
  (define b (new-buffer! name #:mode mode #:text text))
  (set-current-buffer! b)
  b)
(define (view-of b) (send (engine-document-of b) current-view))
(define (selected-text b)
  (define-values (from to) (buffer-selection b))
  (buffer-substring from to b))

(test-case "a Racket document's menu includes Run Selection and Toggle Comment"
  (define b (new-buffer! "ctx-racket" #:mode 'racket-mode #:text "(+ 1 2)"))
  (set-current-buffer! b)
  (run-hook 'status-changed)
  (define menu (build-popup-menu (editor-menu-groups (send b get-mode))))
  (check-regexp-match #rx"Toggle Comment" (last (labels menu)))
  (check-regexp-match #rx"Run Selection" (list-ref (labels menu) (sub1 (sub1 (length (labels menu)))))))

;; ---- word selection under a right-click outside the selection (RM-058) ----------------
;; The engine's view does it (view.rkt's context-click-at!); the popup after the event, and the
;; word's suggestions, are text-engine-spell-test's.

(test-case "a click outside the selection selects the word under the pointer"
  (define b (shown-tab! "ctx-word" "hello world foo"))
  (define v (view-of b))
  (send v set-caret! 0)                            ; no selection
  (send v context-click-at! 7)                     ; inside "world"
  (check-equal? (call-with-values (lambda () (buffer-selection b)) list) '(6 11))
  (check-equal? (selected-text b) "world"))

(test-case "a click right at a word's edge still selects that word"
  (define b (shown-tab! "ctx-word-edge" "hello world foo"))
  (define v (view-of b))
  (send v context-click-at! 11)                    ; right after "world", before the space
  (check-equal? (selected-text b) "world")
  (send v context-click-at! 15)                    ; end of the document, right after "foo"
  (check-equal? (selected-text b) "foo"))

(test-case "a click inside the current selection leaves it alone"
  (define b (shown-tab! "ctx-word-keep" "hello world foo"))
  (define v (view-of b))
  (send v set-selection! 0 5)                      ; "hello" selected
  (send v context-click-at! 2)                     ; inside the selection
  (check-equal? (call-with-values (lambda () (buffer-selection b)) list) '(0 5)))

(test-case "a click outside the current selection replaces it with the word under the pointer"
  (define b (shown-tab! "ctx-word-replace" "hello world foo"))
  (define v (view-of b))
  (send v set-selection! 0 5)                      ; "hello" selected
  (send v context-click-at! 13)                    ; outside, inside "foo"
  (check-equal? (selected-text b) "foo"))

;; ---- context-click-event?: right-click, and Ctrl-click on macOS only ------------------

(test-case "context-click-event? recognizes a right-click on every platform"
  (check-true (context-click-event? (new mouse-event% [event-type 'right-down]))))

(test-case "context-click-event?: Ctrl-click opens it on macOS, not on Windows"
  (define e (new mouse-event% [event-type 'left-down] [control-down #t]))
  (parameterize ([current-platform 'mac]) (check-true (context-click-event? e)))
  (parameterize ([current-platform 'windows]) (check-false (context-click-event? e))))

(test-case "a plain left-click is never a context click"
  (check-false (context-click-event? (new mouse-event% [event-type 'left-down]))))

;; ---- double and triple click, the streak (RM-069), and a right-click at a position -----------
;; The engine view's on-event counts clicks within 400 ms and 4 px; the right-click that pops the
;; menu up after its event is handled is text-engine-spell-test's ("a right-click pops the menu up
;; after its event is handled, never inside it").
;; The app's own view is never laid out in a hidden window (1x1), so each case draws the tab's
;; document in a view of fixed size, as the engine's own tests do.
(define hidden-frame (new frame% [label "ctx"]))
(define (sized-view b)
  (new text-view% [parent hidden-frame] [doc (send (engine-document-of b) get-shared-doc)]
       [prose? #t] [fixed-size (cons 600 300)]))
(define (mouse! v type x y)
  (send v on-event (new mouse-event% [event-type type] [x x] [y y] [left-down (eq? type 'left-down)])))
(define (click! v x y) (mouse! v 'left-down x y) (mouse! v 'left-up x y))
;; the x of the first pixel column at row y that lands on position p
(define (x-of v p y) (let loop ([x 0]) (if (or (>= (send v position-at x y) p) (> x 3000)) x (loop (add1 x)))))

(test-case "a double click selects the word, a triple click the line"
  (define b (shown-tab! "ctx-streak" "alpha beta gamma\nsecond line"))
  (define v (sized-view b))
  (define x (x-of v 8 20))
  (click! v x 20) (click! v x 20)
  (check-equal? (selected-text b) "beta")
  (click! v x 20)
  (check-equal? (selected-text b) "alpha beta gamma\n" "the third click of the streak selects the line"))

(test-case "clicks too far apart in time do not chain"
  (define b (shown-tab! "ctx-slow" "alpha beta gamma"))
  (define v (sized-view b))
  (define x (x-of v 8 20))
  (click! v x 20)
  (sleep 0.45)
  (click! v x 20)
  (check-equal? (selected-text b) "" "the second click, too late, only places the caret"))

(test-case "a click at another position resets the streak"
  (define b (shown-tab! "ctx-moved" "alpha beta gamma"))
  (define v (sized-view b))
  (define x1 (x-of v 8 20))
  (define x2 (x-of v 14 20))
  (click! v x1 20)
  (click! v x2 20)
  (check-equal? (selected-text b) "" "the click elsewhere is a first click")
  (click! v x2 20)
  (check-equal? (selected-text b) "gamma" "and the next one there, a double click"))

(test-case "a right-click at device coordinates selects the word there"
  (define b (shown-tab! "ctx-right" "alpha beta gamma"))
  (define v (sized-view b))
  (mouse! v 'right-down (x-of v 8 20) 20)
  (check-equal? (selected-text b) "beta"))

;; ---- the tab context menu's commands (RM-071) ------------------------------------------

(test-case "tab-context-menu-groups: Close/Close Others/Close Right, then Copy Path/Reveal"
  (check-equal? (tab-context-menu-groups)
                '((close-tab close-other-tabs close-tabs-to-right) (copy-tab-path reveal-in-file-manager))))

(define (fresh-tabs names)
  (define bs (for/list ([n names]) (new-buffer! n)))
  (for ([b (all-buffers)] #:unless (or (memq b bs) (messages-buffer? b))) (kill-buffer! b))
  (set-current-buffer! (car bs))
  bs)

(test-case "Close Others closes every tab but the current one"
  (define bs (fresh-tabs '("keep" "a" "b")))
  (run-command 'close-other-tabs)
  (check-equal? (map (lambda (b) (send b get-name)) (visible-buffers)) '("keep")))

(test-case "Close Others is disabled when this is the only tab"
  (fresh-tabs '("solo"))
  (check-false (command-enabled? (find-command 'close-other-tabs))))

(test-case "Close Tabs to the Right closes only what is after this tab"
  (define bs (fresh-tabs '("a" "b" "c" "d")))
  (set-current-buffer! (cadr bs))                  ; "b"
  (run-command 'close-tabs-to-right)
  (check-equal? (map (lambda (b) (send b get-name)) (visible-buffers)) '("a" "b")))

(test-case "Close Tabs to the Right is disabled on the last tab"
  (define bs (fresh-tabs '("a" "b")))
  (set-current-buffer! (last bs))
  (check-false (command-enabled? (find-command 'close-tabs-to-right))))

(test-case "Copy Path puts the file's path on the clipboard"
  (define p (make-temporary-file "ctx-copy-path~a.txt"))
  (define b (open-file! p))
  (set-current-buffer! b)
  (run-command 'copy-tab-path)
  (check-equal? (send the-clipboard get-clipboard-string 0) (path->string p))
  (delete-file p))

(test-case "Copy Path and Reveal are disabled for an untitled (unsaved) document"
  (fresh-tabs '("untitled-ish"))
  (check-false (command-enabled? (find-command 'copy-tab-path)))
  (check-false (command-enabled? (find-command 'reveal-in-file-manager))))

(test-case "Reveal in Finder/Explorer builds the argv without running anything"
  (define p (build-path (find-system-path 'home-dir) "notes.txt"))
  (check-equal? (parameterize ([current-platform 'mac]) (reveal-argv p)) (list "open" "-R" (path->string p)))
  (check-equal? (parameterize ([current-platform 'windows]) (reveal-argv p))
                (list "explorer" (format "/select,~a" (path->string p)))))

(test-case "launch! actually runs an argv (with a harmless one, proving the subprocess arity)"
  (check-true (launch! '("true")))
  (check-false (launch! '("no-such-rackmac-test-executable"))))

;; ---- menu on-demand enabling (RM-065) ---------------------------------------------------

(test-case "opening the Edit menu enables Cut/Copy only when there is a selection"
  (define b (new-buffer! "menu-enable" #:text "some text"))
  (set-current-buffer! b)
  (run-hook 'status-changed)
  (send (menu-for-title "Edit") on-demand)
  (check-false (send (menu-item-for 'cut) is-enabled?))
  (set-buffer-selection! 0 4 b)
  (run-hook 'status-changed)
  (send (menu-for-title "Edit") on-demand)
  (check-true (send (menu-item-for 'cut) is-enabled?))
  (check-true (send (menu-item-for 'copy) is-enabled?)))

(test-case "File > Save disables once there is nothing to save"
  (define b (new-buffer! "menu-save"))
  (set-current-buffer! b)
  (insert-text "x" b)
  (run-hook 'status-changed)
  (send (menu-for-title "File") on-demand)
  (check-true (send (menu-item-for 'save) is-enabled?))
  (define p (make-temporary-file "menu-save~a.txt"))
  (send b save-to! p)
  (send (menu-for-title "File") on-demand)
  (check-false (send (menu-item-for 'save) is-enabled?))
  (delete-file p))
