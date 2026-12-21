#lang racket/base
;; The real main window, built but never shown: it shows the current tab's view, and find/replace
;; and the tab strip behave. (The OS -> window step still needs a
;; person or CI with a display; see issue "Verify real keystrokes".)
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require rackunit racket/class  racket/string racket/list racket/file
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt"
         "../rackmac/command.rkt" "../rackmac/platform.rkt" "../rackmac/ui/layout.rkt"
         "../rackmac/ext/library/folders.rkt" "../rackmac/ext/library/new-note.rkt" "../rackmac/settings.rkt"
         (only-in "../rackmac/buffer-caret.rkt" text-model-document)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/text-engine/view-rally.rkt" text-view-rally%)
         (only-in "../rackmac/text-engine/layout.rkt" lay-wrap prose-wrap-width))   ; the Markdown engine Language

;; The text a test edits and reads: the tab's engine document (G2).
(define (ed b) (text-model-document b))

;; #276: the "+" button and New Document's toolbar/menu slot now make a note, which needs a
;; Library folder to put it in.
(define lib-dir (make-temporary-file "rackmac-window-lib~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string lib-dir)))
(setting-set! 'library-folders '())
(add-library-folder-path! lib-dir)

(define f (open-test-window!))                ; hidden: show is never called

;; A document the app makes: an engine tab, as the window shows it.
(define (doc text [pos 0])
  (define b (new-buffer! "w"))
  (set-current-buffer! b)
  (send (ed b) insert text)
  (send (ed b) set-position pos)
  b)

(test-case "the window shows the current buffer in its view"
  (define b (doc "hello"))
  (check-eq? (main-document-view) (send (engine-document-of b) current-view)))

;; Typing, a shortcut and Undo reaching the buffer through the window's canvas were the canvas's: the
;; engine's view takes its own keys (the plain-text engine test: its keys, Undo and Redo;
;; text-engine-features-test for Duplicate Line and the other line commands).

;; ---- margins and the readable measure, on the window's real view --------------------------------

(define (view-after-layout!)
  (send f reflow-container)               ; the window is never shown: lay it out when asked
  (main-document-view))

(test-case "code has comfortable margins and does not wrap; prose sits centered on a page"
  (define code (new-buffer! "w.rkt" #:mode 'racket-mode #:text "(define x 1)"))
  (set-current-buffer! code)
  (define v (view-after-layout!))
  (check-true (is-a? v text-view-rally%))
  (check-equal? (send v get-x-inset) editor-inset-x "code: the editor's own inset")
  (check-false (lay-wrap (send v current-layout)) "code does not wrap")
  (define prose (new-buffer! "w.txt" #:text "some prose"))
  (set-current-buffer! prose)
  (define pv (view-after-layout!))
  (define-values (cw ch) (send pv get-client-size))
  (check-true (> cw 100) (format "the view has a width: ~a" cw))
  (check-true (> (send pv get-x-inset) editor-inset-x) "the window is wider than the measure, so the page is centered")
  (define-values (xi ww) (prose-wrap-width cw (send pv get-font) prose-measure centered-inset))
  (check-= (send pv get-x-inset) xi 0.001 "centered at the measure"))

(test-case "prose wraps at a readable measure"
  (define prose (new-buffer! "w.txt" #:text "some prose"))
  (set-current-buffer! prose)
  (define v (view-after-layout!))
  (define-values (cw ch) (send v get-client-size))
  (define-values (xi ww) (prose-wrap-width cw (send v get-font) prose-measure centered-inset))
  ;; 80 columns of a 15 pt face: 8 to 10 px a column, whatever the face, is 640 to 800 px; a wrong
  ;; formula (the window's width, 100 columns, the font size) lands outside
  (check-true (<= 600 ww 800) (format "80 columns of the editor font: ~a" ww))
  (check-true (< ww (- cw (* 2 editor-inset-x))) "narrower than the window")
  (check-= (lay-wrap (send v current-layout)) ww 0.001 "wrapped at the measure"))

;; ---- find and replace: tests/find-session-test.rkt (the find bar's state, no window) and
;; tests/rally-app-find-test.rkt (the bar on Rally).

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
  (check-eq? (send (current-buffer) get-mode) 'markdown-mode))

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
