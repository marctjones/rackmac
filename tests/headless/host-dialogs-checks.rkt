#lang racket/base
;; Run by tests/host-dialogs-test.rkt in a process of its own with RALLY_HOST=headless: Save's
;; prompts, the picker and the recovery dialog on Rally's headless host, with racket/gui never loaded.
(require "../isolated-home.rkt")   ; first: before any ../../rackmac module reads a setting (RACKMAC_TEST in the sweep)
(require rackunit racket/class racket/list
         "../../rackmac/host.rkt" "../../rackmac/saving.rkt" "../../rackmac/picker.rkt"
         "../../rackmac/ui/recovery-dialog.rkt"
         (only-in "../../rally/host/window.rkt" current-choice-answer current-file-choice headless-close-box!
                  headless-control open-window window-close!)
         (only-in "../../rally/controls/simple.rkt" text)
         (only-in "../../rally/host/native/backend.rkt" host-key))

(test-case "the host is headless and racket/gui is not loaded"
  (check-eq? (current-host) 'headless)
  (check-false (module-declared? 'racket/gui/base #f)))

;; a tab as saving.rkt sees it: a name is all the prompts ask
(define tab (new (class object% (super-new) (define/public (get-name) "notes.md"))))

(test-case "Save changes? is the OS alert: its buttons map to save, discard and cancel"
  (for ([answer '(0 1 2 #f)] [want '(save discard cancel cancel)])
    (define asked #f)
    (parameterize ([current-choice-answer (lambda (message buttons) (set! asked (list message buttons)) answer)])
      (check-eq? ((confirm-save-changes) tab) want))
    (check-equal? asked '("Save changes to notes.md?" ("Save" "Don't Save" "Cancel")))))

(test-case "Save As is the OS save panel: the name suggested, the path chosen, or #f"
  ;; the panel goes on a window, as it does over the main one
  (define w (open-window (text "main")))
  (define asked #f)
  (parameterize ([current-file-choice (lambda (mode title dir name filters multiple?)
                                        (set! asked (list mode title name))
                                        (list "/tmp/out.md"))])
    (check-equal? ((choose-save-path) tab #f) (string->path "/tmp/out.md")))
  (check-equal? asked '(save "Save as" "notes.md"))
  (parameterize ([current-file-choice (lambda args #f)])
    (check-false ((choose-save-path) tab #f)))
  (window-close! w))

(define items '(("Save" "⌘S" save) ("Undo" "⌘Z" undo)))
(define (pick-with script)
  (call-soon (lambda () (script (current-picker))))
  (pick "Test" items))

(test-case "the picker is a Rally window: typing and Return choose"
  (check-eq? (pick-with (lambda (s) (send s type! "und") (send s key! 'enter))) 'undo)
  (check-false (current-picker) "closed once it answered"))

(test-case "closing the picker's window cancels it"
  (check-false (pick-with (lambda (s) (headless-close-box! (send s get-window)))))
  (check-false (current-picker)))

(define (newest-window) (last ((headless-control) 'windows)))
(define (post-key! h key)
  ((headless-control) 'post! (host-key h 'key-down key '()))
  ((headless-control) 'post! (host-key h 'key-up key '())))
(define rows '(("a" "One — Plain Text") ("b" "Two — Plain Text")))

(test-case "the recovery dialog is a Rally window; Return answers with every row's choice"
  (call-soon (lambda () (post-key! (newest-window) 'enter)))
  (check-equal? (recovery-dialog rows) '(("a" . restore) ("b" . restore)))
  (check-equal? ((headless-control) 'windows) '() "its window is closed"))

(test-case "closing the recovery dialog's window keeps every backup, as OK does"
  (call-soon (lambda () ((headless-control) 'close! (newest-window))))
  (check-equal? (recovery-dialog rows) '(("a" . restore) ("b" . restore))))
