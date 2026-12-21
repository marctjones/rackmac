#lang racket/base
;; The start screen on Rally (#277 start-view, #782): its model (title, subtitle, the four actions,
;; Recent only while the sidebar is hidden, Get Started), the Rally elements drawn from it (a click on
;; an action runs it, a Recent row opens its note), Show Start Screen, Get Started's bundled note, and
;; skip-start-screen. The window's side (shown in place of the document, hidden once one opens) is
;; tests/lib-rally-test.rkt's, through the app. Headless, on Rally's host.
(require "headless-host.rkt")   ; first: the start screen is Rally elements; no racket/gui
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file racket/list
         "../rackmac/ext/library/folders.rkt" "../rackmac/ext/library/new-note.rkt"
         "../rackmac/ext/library/start-screen.rkt" "../rackmac/ext/library/recents.rkt"
         "../rackmac/ext/library/ui/start-screen.rkt"
         "../rackmac/settings.rkt" "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/hook.rkt"
         (only-in "../rackmac/start-slot.rkt" start-screen-pane start-screen-shown? show-start-screen! hide-start-screen!)
         (only-in "../rackmac/sidebar-slot.rkt" register-sidebar! set-sidebar-shown!)
         (only-in "../rally/elements/text.rkt" text)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/buffer-api.rkt" insert-text)
         (only-in "../rally/signal.rkt" signal-ref)
         (only-in "../rally/element.rkt" property element-children element-visible?)
         (only-in "../rally/elements/list-view.rkt" list-view? list-view-rows)
         (only-in "../rally/item-source.rkt" rows-count rows-ref source-label source-row-item))

(define dir (make-temporary-file "rackmac-startview~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(setting-set! 'library-folders '())
(setting-set! 'skip-start-screen #f)
(define lib (build-path dir "Notes"))
(make-directory* lib)
(add-library-folder-path! lib)
(enable-recent-tracking!)
;; a side panel stands in for the Library's sidebar; hidden, so the screen shows Recent itself
(register-sidebar! (lambda () (text "side panel")))
(set-sidebar-shown! #f)

(define (close-all!) (for ([b (all-buffers)] #:unless (messages-buffer? b)) (kill-buffer! b)))
(define (model) (current-start-model))

;; The screen's elements, as the window shows them
(define screen (start-screen-pane))
(define (elements e) (cons e (append* (map elements (element-children e)))))
(define (named name) (or (findf (lambda (e) (equal? (property e 'name) name)) (elements screen))
                         (error 'named "no element ~s" name)))
(define (press! name) ((property (named name) 'action)))
(define (recent-list) (findf (lambda (e) (and (list-view? e) (equal? (property e 'name) "Recent"))) (elements screen)))
(define (recent-items)
  (define rs (list-view-rows (recent-list)))
  (for/list ([i (in-range (rows-count rs))]) (source-row-item (rows-ref rs i))))
(define (recent-labels) (map (lambda (it) (source-label (property (recent-list) 'source) it)) (recent-items)))

(test-case "the model: title, plain subtitle, the four actions, Get Started"
  (define m (model))
  (check-equal? (start-model-title m) "Rackmac")
  (check-equal? (start-model-subtitle m) "Notes in plain Markdown files, in folders you choose.")
  (check-false (regexp-match? #rx"!" (start-model-subtitle m)) "README-like copy, no exclamation marks")
  (check-equal? (map cdr (start-model-actions m)) '("New Note" "Add Folder…" "Open…" "From Template…"))  ; #353
  (check-equal? (start-model-link m) '(open-getting-started . "Get Started")))

(test-case "Recent is in the model only while the sidebar is hidden (the sidebar has its own)"
  (check-not-false (start-model-recent (model)))
  (set-sidebar-shown! #t)
  (check-false (start-model-recent (model)))
  (check-false (element-visible? (recent-list)) "the screen hides its list")
  (set-sidebar-shown! #f)
  (check-true (element-visible? (recent-list))))

(test-case "the elements: an equal button per action, and Get Started"
  (for ([label '("New Note" "Add Folder…" "Open…" "From Template…" "Get Started")])
    (check-not-false (named label))))

(test-case "a click on an action runs it"
  (close-all!)
  (press! "New Note")
  (check-regexp-match #rx"^Untitled" (send (current-buffer) get-name)))

(test-case "the Start Screen command shows it, and is dimmed while it is up"
  (hide-start-screen!)
  (check-true (command-enabled? (find-command 'show-start-screen)))
  (run-command 'show-start-screen)
  (check-true (start-screen-shown?))
  (check-false (command-enabled? (find-command 'show-start-screen))))

(test-case "Recent lists real files with their folder; a click on a row opens it"
  (close-all!)
  (clear-recent-files!)
  (define p (build-path lib "recent-me.md"))
  (display-to-file "# Hi" p #:exists 'truncate)
  (record-recent-open! (path->string p))
  (run-hook 'buffers-changed)
  (check-equal? (recent-labels) '("recent-me.md"))
  (check-equal? (cadr (car (recent-items))) "Notes" "the row names its folder")
  ((property (recent-list) 'on-activate) (car (recent-items)))
  (check-equal? (send (current-buffer) get-name) "recent-me.md"))

(test-case "a moved or deleted recent file is not offered"
  (close-all!)
  (clear-recent-files!)
  (define gone (build-path lib "gone.md"))
  (display-to-file "x" gone)
  (record-recent-open! (path->string gone))
  (delete-file gone)
  (run-hook 'buffers-changed)
  (check-equal? (recent-labels) '())
  (check-equal? (property (recent-list) 'empty) empty-recent-text))

(test-case "Get Started opens a bundled note with checkboxes, creating it once"
  (close-all!)
  (press! "Get Started")
  (define b (current-buffer))
  (check-regexp-match #rx"Getting started" (send b get-name))
  (check-regexp-match #rx"- \\[ \\]" (buffer-text b))
  (define p (send b get-path))
  (check-true (file-exists? p))
  ;; opening it again reuses the same file rather than overwriting it
  (insert-text "edited" b)
  (send b save-to! p)
  (kill-buffer! b)
  (run-command 'open-getting-started)
  (check-regexp-match #rx"edited" (buffer-text (current-buffer))))

(test-case "skip-start-screen opens the most recent existing note instead"
  (close-all!)
  (clear-recent-files!)
  (define p (build-path lib "skip-me.md"))
  (display-to-file "hi" p #:exists 'truncate)
  (record-recent-open! (path->string p))
  (setting-set! 'skip-start-screen #t)
  (maybe-skip-start-screen!)
  (check-equal? (send (current-buffer) get-name) "skip-me.md")
  (setting-set! 'skip-start-screen #f))

(test-case "skip-start-screen with nothing to open opens nothing"
  (close-all!)
  (clear-recent-files!)
  (setting-set! 'skip-start-screen #t)
  (maybe-skip-start-screen!)
  (check-true (no-document-open?))
  (setting-set! 'skip-start-screen #f))
