#lang racket/base
;; What a part of the person's adds to the window (rackmac #975): a panel of its own, menu items, toolbar buttons and a line in Settings.
;; It gets no more by them than it was given, a broken one leaves the window as it was, and all of it goes with the part.
(require "isolated.rkt" "support.rkt" rackunit racket/runtime-path
         (only-in "../../rally/rally/main.rkt" window-content)
         (only-in "../../rally/rally/dock.rkt" dock-panes)
         (only-in "../../rally/rally/element.rkt" element-descendants element-semantics semantics-name)
         (only-in "../../rally/rally/test.rkt" current-file-choice window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../panel.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define (panes) (dock-panes (shown-layout (current-workspace))))
(define (has? kind name) (pair? (registry-entries kind name)))
(define (words-shown)
  (window-run-frame! shell)
  (for*/list ([e (in-list (element-descendants (window-content shell)))] [s (in-value (element-semantics e))] #:when s) (semantics-name s)))
(define (shows? words) (and (member words (words-shown)) #t))
(define (show-panel! name) (run! #f 'show-panel name) (turns))

(define-runtime-path tally "../../docs/guide/parts/tally")
(test-case "the guide's part shows a panel of its own, and has its command in a menu and the toolbar; all of it goes with the part"
  (define p (load-approved! tally))
  (check-true (has? 'panel 'tally))
  (check-true (has? 'menu-item 'count-one))
  (check-true (has? 'toolbar-item 'count-one))
  (show-panel! 'tally)
  (until "the panel to be described" (lambda () (shows? "Counted: 0")))
  (check-equal? (run! #f 'count-one) 'done)
  (until "the count to show" (lambda () (shows? "Counted: 1")))
  (end-part! p)
  (until "the panel to leave the window" (lambda () (not (memq 'tally (panes)))))
  (for ([kind '(panel menu-item toolbar-item command)] [name '(tally count-one count-one count-one)]) (check-false (has? kind name))))

(test-case "a panel of rows sees the document in front, and no other"
  (define p
    (load-approved!
     (part-folder 'rows '() '(require rackmac/shell rackmac/text) '(provide start)
                  '(define (start grants)
                     (register! 'panel 'rows (panel "Rows" 'right (lambda (ctx) (list (rope->string (document-text (context-value ctx)))))))))))
  (void (open-file! (put! "one.txt" "1")))
  (define two (open-file! (put! "two.txt" "2")))
  (show-panel! 'rows)
  (check-equal? ((panel-content (panel-named 'rows)) (make-context (current-workspace) #:view two)) '("2"))
  (check-exn #rx"workspace-documents: unbound"
             (lambda () (load-approved! (part-folder 'peeks '() '(define (all ctx) (workspace-documents (context-workspace ctx)))))))
  (end-part! p)
  (turns)
  (close-all!))

;; Loads a part that registers this and has a command `own`, and ends it.
(define serial 0)
(define (registering needs kind name value)
  (set! serial (add1 serial))
  (end-part!
   (load-approved!
    (part-folder (string->symbol (format "adds-~a" serial)) `((needs ,@needs))
                 `(require rackmac/shell ,@(if (member '(view elements) needs) '(rackmac/elements) '())) '(provide start)
                 `(define (start grants)
                    (register! 'command 'own (make-command 'own void #:title "Own" #:help "Does nothing."))
                    (register! ',kind ',name ,value))))))
(define-syntax-rule (refused rx e) (check-exn rx (lambda () e)))

(test-case "a part's items run its own commands, and another's only when it was given them"
  (registering '() 'menu-item 'its-own '(menu-item 'own 'edit 90 10))
  (registering '() 'status-segment 'its-own '(status-segment (lambda (ctx) "here") 'own 90))
  (refused #rx"call .command show-panel" (registering '() 'menu-item 'others '(menu-item 'show-panel 'edit 90 10)))
  (refused #rx"call .command show-panel" (registering '() 'toolbar-item 'others '(toolbar-item 'show-panel 'add 90 10)))
  (refused #rx"call .command show-panel" (registering '() 'status-segment 'others '(status-segment (lambda (ctx) "here") 'show-panel 90)))
  (registering '((call (command show-panel))) 'menu-item 'others '(menu-item 'show-panel 'edit 90 10)))

(test-case "a part does not take the place of Rackmac's own items, nor of a panel"
  (refused #rx"take the name" (registering '() 'menu-item 'undo '(menu-item 'own 'edit 10 10)))
  (refused #rx"take the name" (registering '() 'panel 'activity '(panel "Activity Log" 'bottom (lambda (ctx) '())))))

(test-case "rows of a type are opened by a command that the part may run"
  (refused #rx"call .command open-note" (registering '() 'panel 'notes '(panel "Notes" 'right (lambda (ctx) '()) #:type 'note-file)))
  (refused #rx"only the kernel" (registering '() 'panel 'notes '(panel "Notes" 'right (lambda (ctx) '()) #:type (lambda (v) 'note-file)))))

(test-case "a button with a picture that Rally does not have is refused, and so are lines in Settings for what is not the part's"
  (refused #rx"does not satisfy" (registering '() 'toolbar-item 'its-own '(toolbar-item 'own 'no-such-picture 90 10)))
  (refused #rx"replace .setting editor.wrap" (registering '() 'settings-item 'editor.wrap '(settings-item "Wrap" #f "Text" 1 'switch)))
  (refused #rx"only the kernel" (registering '() 'settings-item 'mine '(settings-item "Mine" #f "Text" 1 (list 'button "Press" void)))))

(test-case "a panel that fails leaves the window and the note as they were"
  (define view (open-file! (put! "safe.txt" "text")))
  (define p
    (load-approved!
     (part-folder 'failing '() '(require rackmac/shell rackmac/views) '(provide start)
                  '(define (start grants)
                     (register! 'panel 'bad-view (panel "Bad View" 'right (described-view "Bad View" (lambda () (error "it describes nothing")))))
                     (register! 'panel 'bad-rows (panel "Bad Rows" 'bottom (lambda (ctx) (error "it has no rows"))))))))
  (show-panel! 'bad-view)
  (show-panel! 'bad-rows)
  (type! view "more ")
  (turns)
  (check-equal? (text-in view) "more text")
  (check-true (and (memq 'bad-view (panes)) #t))
  (end-part! p)
  (until "both to leave the window" (lambda () (not (or (memq 'bad-view (panes)) (memq 'bad-rows (panes))))))
  (close-all!))

(test-case "a panel stays where it is when its part is loaded again"
  (define (tellings words)
    (part-folder 'again '() '(require rackmac/shell rackmac/views) '(provide start)
                 `(define (start grants)
                    (register! 'panel 'again (panel "Again" 'right (described-view "Again" (lambda () (text/data ,words))))))))
  (define (load-now! words)
    (define at (tellings words))
    (define-values (_manifest hash) (read-part-manifest at))
    (load-part-again! at #:from 'person #:approval (make-approval hash 'again '())))
  (void (load-now! "first"))
  (show-panel! 'again)
  (until "the first" (lambda () (shows? "first")))
  (define p (load-now! "second"))
  (until "the second" (lambda () (shows? "second")))
  (check-true (and (memq 'again (panes)) #t))
  (end-part! p)
  (turns))

(test-case "a command that takes a file asks with the system's dialog, and is given that one file"
  (define path (put! "picked.txt" "picked"))
  (define p
    (load-approved!
     (part-folder 'reader '() '(provide start)
                  '(define got #f)
                  '(define (start grants)
                     (register! 'command 'read-it
                                (make-command 'read-it (lambda (ctx file) (set! got (file-read file))) #:title "Read\u2026" #:help "Reads a file."
                                              #:arguments (list (make-argument 'file file-to-read-type))))
                     (lambda () got)))))
  (parameterize ([current-file-choice (lambda _ (list (path->string path)))])
    (run! #f 'read-it)
    (until "the file to be read" (lambda () ((part-started p)))))
  (check-equal? ((part-started p)) #"picked")
  (end-part! p))
