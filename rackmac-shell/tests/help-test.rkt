#lang racket/base
;; The menu Help: the note to practise in and the guide (rackmac #968).
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         (only-in "../../rally/rally/test.rkt" click! find [type! type-text!] window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../commands.rkt" "../files.rkt" "../help.rkt" "../window.rkt" "../workspace.rkt")

(define-runtime-path texts "../help")
(start-shell!)
(define shell (open-shell!))
(define (record view) (view-record (current-workspace) view))
(define (opened command) (check-equal? (run! #f command) 'done) (until "the note" (lambda () (pair? (open-views)))) (first (open-views)))

(test-case "Get Started opens a note that can be written in, and that is saved only when the person says so"
  (define view (opened 'get-started))
  (check-eq? (document-record-kind (record view)) 'markdown)
  (check-false (read-only-document? (record view)))
  (check-false (unsaved? view))
  (check-true (string-contains? (text-in view) "- [ ] Click the box"))
  (answering "Don't Save" (close-all!)))

(test-case "the start screen has it"
  (turns)
  (window-run-frame! shell)
  (click! (find shell #:role 'button #:name #rx"^Get Started"))
  (until "the note" (lambda () (pair? (open-views))))
  (close-all!))

(test-case "the guide can only be read"
  (define view (opened 'read-guide))
  (check-true (read-only-document? (record view)))
  (define before (text-in view))
  (window-run-frame! shell)
  (type-text! shell "x")
  (turns)
  (check-equal? (text-in view) before)
  (check-false (unsaved? view))
  (close-all!))

(test-case "the keys are those of the system"
  (define said "Shift+Cmd+P, Option+Cmd+U, Cmd+, Option+X and Cmd-click")
  (check-equal? (keys-for 'macosx said) said)
  (check-equal? (keys-for 'windows said) "Ctrl+Shift+P, Ctrl+Alt+U, Ctrl+, Alt+X and Ctrl-click")
  (for ([file (in-directory texts)])
    (check-false (regexp-match? #rx"Cmd|Option" (keys-for 'unix (file->string file))) (path->string file))))
