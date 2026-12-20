#lang racket/base
;; The toolbar: registry (grouping, per-Language items, unloading with extensions) and the
;; native button row in the real (hidden) window: buttons run commands, dim from #:when,
;; follow the Language, show hover hints, and the row can be hidden.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require "engine-test-language.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/file
         "../rackmac/toolbar.rkt" "../rackmac/owner.rkt" "../rackmac/mode.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/ext/find/find-bar.rkt" "../rackmac/ext/base/toolbar-defaults.rkt" "../rackmac/editor.rkt"
         "../rackmac/frame.rkt" "../rackmac/command.rkt" "../rackmac/hook.rkt"
         "../rackmac/ext/library/folders.rkt" "../rackmac/ext/library/new-note.rkt" "../rackmac/settings.rkt"
         (only-in "../rackmac/buffer-api.rkt" set-buffer-selection! insert-text))

;; #276: the toolbar's "New" button is now New Note, which needs a Library folder.
(define lib-dir (make-temporary-file "rackmac-toolbar-lib~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string lib-dir)))
(setting-set! 'library-folders '())
(add-library-folder-path! lib-dir)

(define (names groups) (map (lambda (g) (map toolbar-item-command g)) groups))

;; ---- registry ----------------------------------------------------------------------

(test-case "default toolbar: file, edit, then Search commands at the end (three groups at most, HIG)"
  (check-equal? (names (toolbar-items-for 'text-mode))
                '((new-note open-file save) (undo redo cut copy paste find) (command-palette))))

(test-case "Language items appear only for that Language and its children"
  (check-not-false (member '(run-selection) (names (toolbar-items-for 'racket-mode))) "Run for Racket")
  (check-false (member '(run-selection) (names (toolbar-items-for 'markdown-mode))))
  (register-mode! 'tb-child-mode #:parent 'racket-mode)
  (check-not-false (member '(run-selection) (names (toolbar-items-for 'tb-child-mode))) "inherited"))

(test-case "adding the same command twice does not duplicate it"
  (define ext (make-extension "tb"))
  (parameterize ([current-extension ext])
    (add-toolbar-item! 'zoom-in #:group 'tb-view)
    (add-toolbar-item! 'zoom-in #:group 'tb-view))
  (check-equal? (count (lambda (i) (eq? (toolbar-item-command i) 'zoom-in)) (toolbar-items)) 1)
  (unload-extension! ext))

(test-case "items an extension adds or removes are restored when it unloads"
  (define before (toolbar-items))
  (define ext (make-extension "tb"))
  (parameterize ([current-extension ext])
    (add-toolbar-item! 'zoom-in #:group 'tb-view)
    (remove-toolbar-item! 'find))
  (check-false (member '(find) (names (toolbar-items-for 'text-mode))))
  (unload-extension! ext)
  (check-equal? (toolbar-items) before))

;; ---- the button row in the window ------------------------------------------------------

(define f (make-main-frame))
(define tb (main-toolbar))
(define (doc text mode)
  (define b (new-engine-buffer! "tb" #:mode mode #:text text))   ; prose: an engine tab (G2)
  (set-current-buffer! b)
  b)
(define (click name) (send (send tb button-for name) command (new control-event% [event-type 'button])))
(define (enabled? name) (send (send tb button-for name) is-enabled?))

(test-case "the window shows one button per toolbar item, in order"
  (doc "" 'text-mode)
  (check-equal? (send tb button-commands) '(new-note open-file save undo redo cut copy paste find command-palette)))

(test-case "switching to a Racket document adds Run; back to text removes it"
  (doc "" 'racket-mode)
  (check-not-false (memq 'run-selection (send tb button-commands)))
  (doc "" 'text-mode)
  (check-false (memq 'run-selection (send tb button-commands))))

(test-case "a button runs its command"
  (define b (doc "abc" 'text-mode))
  (click 'new-note)
  (check-not-eq? (current-buffer) b "New Note made a new tab"))

(test-case "Cut and Copy dim without a selection and light up with one"
  (define b (doc "some text" 'text-mode))
  (run-hook 'status-changed)
  (check-false (enabled? 'cut))
  (check-false (enabled? 'copy))
  (set-buffer-selection! 0 4 b)               ; a selection change fires status-changed
  (check-true (enabled? 'cut))
  (check-true (enabled? 'copy)))

(test-case "Undo lights up after an edit; Save dims once saved"
  (define b (doc "" 'text-mode))
  (run-hook 'status-changed)
  (check-false (enabled? 'undo))
  (insert-text "x" b)
  (run-hook 'after-command 'self-insert)
  (check-true (enabled? 'undo))
  (define p (make-temporary-file "tb~a.txt"))
  (send b save-to! p)
  (check-false (enabled? 'save) "nothing to save"))

(test-case "hovering a button shows its name and shortcut in the status bar"
  (define echoed #f)
  (define (spy s) (set! echoed s))
  (add-hook! 'echo spy)
  (define btn (send tb button-for 'save))
  (send tb on-subwindow-event btn (new mouse-event% [event-type 'enter]))
  (check-regexp-match #rx"^Save [(].+S[)]$" echoed)
  (send tb on-subwindow-event btn (new mouse-event% [event-type 'leave]))
  (check-equal? echoed "")
  (remove-hook! 'echo spy))

(test-case "View > Show Toolbar hides and shows the row"
  (check-true (toolbar-shown?))
  (run-command 'toggle-toolbar)
  (check-false (memq tb (send f get-children)))
  (run-command 'toggle-toolbar)
  (check-eq? (car (send f get-children)) tb "back on top"))

(test-case "an extension's toolbar item appears in the window and leaves when it unloads"
  (doc "" 'text-mode)
  (define ext (make-extension "tb"))
  (parameterize ([current-extension ext]) (add-toolbar-item! 'zoom-in #:group 'tb-view))
  (check-not-false (memq 'zoom-in (send tb button-commands)))
  (unload-extension! ext)
  (check-false (memq 'zoom-in (send tb button-commands))))

;; ---- with nothing open: only the tools that apply (first live look, 2026-09-26) ------------

(test-case "registry: with no document, only New Note and Open (the owner's rule, 2026-10-20)"
  (check-equal? (names (toolbar-items-for 'text-mode #:document? #f))
                '((new-note open-file)))
  (check-equal? (names (toolbar-items-for 'racket-mode #:document? #f))
                '((new-note open-file)) "no Run either")
  (define ext (make-extension "tb"))
  (parameterize ([current-extension ext])
    (add-toolbar-item! 'zoom-in #:group 'tb-view)
    (add-toolbar-item! 'zoom-out #:group 'tb-view #:document? #f))
  (check-equal? (names (toolbar-items-for 'text-mode #:document? #f))
                '((new-note open-file) (zoom-out))
                "an extension's item is a document tool unless it says otherwise")
  (unload-extension! ext))

(define (close-all!) (for ([b (all-buffers)] #:unless (messages-buffer? b)) (kill-buffer! b)))

(test-case "the start screen's toolbar hides document tools rather than dimming them"
  (close-all!)
  (check-true (start-screen-shown?))
  (check-equal? (send tb button-commands) '(new-note open-file))
  (for ([n '(new-note open-file)])
    (check-true (enabled? n) (format "~a works with nothing open" n)))
  (doc "" 'text-mode)
  (check-false (start-screen-shown?))
  (check-equal? (send tb button-commands)
                '(new-note open-file save undo redo cut copy paste find command-palette)
                "the document tools come back with a document")
  (show-start-screen!)                          ; what Help > Start Screen runs
  (check-equal? (send tb button-commands) '(new-note open-file)
                "Help > Start Screen over an open document: the same short row")
  (doc "" 'text-mode)
  (check-not-false (memq 'save (send tb button-commands))))

(test-case "overflow: buttons that do not fit go into More, and the toolbar never widens the window"
  (register-mode! 'tb-wide-mode #:parent 'text-mode)
  (engine-test-language! 'tb-wide-mode)
  (define extra (for/list ([i (in-range 24)]) (string->symbol (format "tb-wide-~a" i))))
  (for ([n (in-list extra)] [i (in-naturals)])
    (register-command! n void #:title (format "Wide Tool ~a" i))
    (add-toolbar-item! n #:group (if (< i 12) 'wide-a 'wide-b) #:mode 'tb-wide-mode))
  (send f resize 900 600)
  (doc "" 'tb-wide-mode)
  (for ([i 20]) (sleep/yield 0.01))
  (send f reflow-container)           ; the window is never shown: lay it out, so the toolbar has its width
  (for ([i 20]) (sleep/yield 0.01))
  (send tb refit-now!)
  (define-values (min-w min-h) (send tb get-graphical-min-size))
  (check-true (<= min-w 900) "the toolbar asks for no more than the window has")
  (check-equal? (send f get-width) 900 "the window keeps its width")
  (define shown (send tb button-commands))
  (define folded (send tb overflow-commands))
  (check-true (pair? folded) "some buttons do not fit at 900")
  (check-not-false (send tb get-more-button))
  (check-not-false (memq 'command-palette shown) "the end item always shows")
  (check-equal? (append (remq 'command-palette shown) folded)
                (remq 'command-palette (map toolbar-item-command (append* (toolbar-items-for 'tb-wide-mode))))
                "shown then folded is the whole row, in order")
  (check-equal? (for/list ([it (send (send tb more-menu) get-items)] #:when (is-a? it labelled-menu-item<%>))
                  (send it get-label))
                (for/list ([n folded]) (command-menu-label n))
                "More lists the folded buttons")
  (send f resize 2600 600)
  (send f reflow-container)
  (for ([i 20]) (sleep/yield 0.01))
  (send tb refit-now!)
  (check-equal? (send tb overflow-commands) '() "a wide window shows them all")
  (send f resize 1100 760)
  (for ([n extra]) (remove-toolbar-item! n #:mode 'tb-wide-mode))
  (void (doc "" 'text-mode)))
