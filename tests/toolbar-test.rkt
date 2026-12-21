#lang racket/base
;; The toolbar's registry: grouping, per-Language items, unloading with extensions, and what shows with no
;; document. The row of buttons in the window is #836.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require "engine-test-language.rkt")
(require rackunit racket/class  racket/list racket/file
         "../rackmac/toolbar.rkt" "../rackmac/owner.rkt" "../rackmac/mode.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/ext/find/find-bar.rkt" "../rackmac/ext/base/toolbar-defaults.rkt" "../rackmac/editor.rkt"
         "../rackmac/command.rkt" "../rackmac/hook.rkt"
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

;; The button row in the window (buttons, dimming, hints, hiding, overflow, the start screen's short row) is the
;; Rally window's toolbar row, #836: its tests return with it.
