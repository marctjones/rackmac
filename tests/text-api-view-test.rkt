#lang racket/base
;; rackmac/text-api, part 2 (TEXT-API; docs/TEXT-API-DESIGN.md): the view a note's state is shown in, read and set
;; through the door, and Markdown's own reads agreeing with it. Split from tests/text-api-test.rkt at Markdown's move:
;; this file requires Markdown's modules statically and never calls the loader (rule 6); that the extension's
;; text-api is the app's one instance is text-api-test's (loader) case.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class
         "../rackmac/command.rkt" "../rackmac/editor.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text call-with-edit-group)
         (prefix-in t: "../rackmac/text-api.rkt")
         (only-in "../rackmac/text-engine/engine-extensions.rkt" engine-extensions)
         (only-in "../rackmac/text-engine/note-view.rkt" note-view-transaction)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/ext/markdown/md-view.rkt" markdown-view) (only-in "../rackmac/ext/markdown/md-view-commands.rkt")
         (only-in "../rackmac/ext/markdown/md-engine-view.rkt" engine-markdown-view))

(define f (open-test-window!))

;; ---- 5. part 2: the view a state is shown in ---------------------------------------------------------------------
(test-case "the view is a core state field set by the transaction alone; no character, no undo step"
  (define s0 (t:make-editor-state "# Title\n" #:extensions (engine-extensions 'markdown #:with '(plain-text))))
  (check-eq? (t:state-note-view s0) 'formatted)
  (check-false (t:state-source-view? s0))
  (define s1 (t:apply-transaction s0 (note-view-transaction s0 'source)))
  (check-eq? (t:state-note-view s1) 'source)
  (check-true (t:state-source-view? s1))
  (check-equal? (t:text->string (t:editor-state-text s1)) "# Title\n")
  (check-false (t:history-can-undo? (t:state-history s1)) "switching is not an undo step")
  (define s2 (t:apply-transaction s1 (t:make-transaction s1 #:changes (list (list 0 0 "x")))))
  (check-eq? (t:state-note-view s2) 'source "an edit keeps the view")
  (check-eq? (t:state-note-view (t:apply-transaction s2 (note-view-transaction s2 'formatted))) 'formatted)
  (check-exn exn:fail:contract? (lambda () (note-view-transaction s0 'both)))
  (define plain (t:make-editor-state "abc"))
  (check-false (t:state-note-view plain) "a state without the field")
  (check-false (t:state-source-view? plain))
  (check-exn exn:fail:contract? (lambda () (t:state-note-view "no state"))))

(test-case "a tab's view: buffer-note-view, markdown-view and the engine's own view agree, and a refused switch leaves them"
  (define b (new-buffer! "view.md" #:mode 'markdown-mode))
  (insert-text "# Title\n\nSome **bold** words.\n" b)
  (set-current-buffer! b)
  (define d (send b local-ref 'document #f))
  (check-eq? (t:buffer-note-view b) 'formatted)
  (check-eq? (markdown-view b) 'formatted)
  (run-command 'toggle-markdown-view)
  (check-eq? (t:buffer-note-view b) 'source)
  (check-eq? (markdown-view b) 'source "markdown-view answers from the core field")
  (check-eq? (engine-markdown-view d) 'source "and Markdown's own copy follows the same effect")
  (check-true (t:state-source-view? (send d get-state)))
  ;; the tab's own record no longer decides: put it out of step, the state wins
  (send b local-set! 'markdown-view 'formatted)
  (check-eq? (markdown-view b) 'source)
  (call-with-edit-group (lambda () (run-command 'toggle-markdown-view)) b)
  (check-eq? (t:buffer-note-view b) 'source "a switch inside an edit group is refused")
  (run-command 'toggle-markdown-view)
  (check-eq? (t:buffer-note-view b) 'formatted)
  (check-eq? (markdown-view b) 'formatted)
  (kill-buffer! b))

(test-case "a tab with no engine document, and a value that is not a tab, have no view"
  (check-false (t:buffer-note-view 'not-a-tab))
  (check-false (t:buffer-note-view #f))
  (define b (new-buffer! "plain.txt"))
  (check-false (t:buffer-note-view b))
  (kill-buffer! b))
