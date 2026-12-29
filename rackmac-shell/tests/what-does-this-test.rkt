#lang racket/base
;; What Does This Do? (rackmac #619): found by name or key, it names each part that made a thing, changes it or stands in for it, and opens
;; where that is written.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/rally/test.rkt" click! find find-all press! [type! type-text!])
         (only-in "../../rally/rally/main.rkt" signal-peek)
         (only-in "../../rally/rally/documents.rkt" document-path)
         (only-in "../../rally/rally/editor.rkt" sel-range-from sel-range-to selection-main)
         "../../rackmac-kernel/main.rkt" "../what-does-this.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define greeter
  (load-approved! (part-folder 'greeter '((needs)) '(require rackmac/shell) '(provide start)
                               '(define (start grants)
                                  (register! 'command 'greet (make-command 'greet void #:title "Greet Someone" #:help "Says hello."))
                                  (register! 'menu-item 'greet (menu-item 'greet 'tools 90 1))
                                  (register! 'setting 'greeter.name (make-setting-spec 'greeter.name string? "you" #:doc "Whom to greet."))))))
(define words-part
  (load-approved! (part-folder 'sayer '((needs (wrap (command greet)) (call (command greet))))
                               '(provide start)
                               '(define (start grants)
                                  (register! 'command 'shout (make-command 'shout void #:title "Shout" #:help "Says it loudly."))
                                  (register! 'key-binding (key-chord "Mod+Alt+7") (invocation-template 'greet '()))
                                  (register! 'wrap '(command . greet) (lambda (run) run))))))

(define (says? rx) (pair? (find-all window #:name rx)))
(define window #f)
(define (about! kind key) (set! window (explain! (thing kind key))) (turns))

(test-case "a command: who made it, who changes it, its keys and its menu, each with its source"
  (about! 'command 'greet)
  (check-true (says? "Greet Someone"))
  (check-true (says? "Says hello."))
  (check-true (says? #rx"^The part .greeter. made it[.]$"))
  (check-true (says? #rx"^The part .sayer. changes what it does[.]$"))
  (check-true (says? #rx"^The part .sayer. gives it the key "))
  (check-true (says? #rx"^The part .greeter. puts it in the menu Tools[.]$"))
  (click! (find window #:role 'button #:name #rx"Show Source: The part .sayer. changes"))
  (turns)
  (define view (last (open-views)))
  (check-regexp-match #rx"sayer/main.rkt$" (path->string (signal-peek (document-path (file-of view)))))
  (check-regexp-match #rx"register! .*wrap" (text-in view))
  (define chosen (selection-main (view-state-selection (view-of (current-workspace) view))))
  (check-regexp-match #rx"^.define .start grants. .*wrap.*$" (substring (text-in view) (sel-range-from chosen) (sel-range-to chosen)) "the line is chosen")
  (close-all!))

(test-case "a key, a setting, a part as a whole, a service and a name"
  (about! 'key (list (key-chord "Mod+Alt+7")))
  (check-true (says? #rx"runs Greet Someone"))
  (check-true (says? #rx"^The part .sayer. has it run Greet Someone"))
  (about! 'key (list (key-chord "Mod+Z")))
  (check-true (says? #rx"in the set of keys named rackmac"))
  (about! 'setting 'greeter.name)
  (check-true (says? "Whom to greet."))
  (about! 'part 'sayer)
  (check-true (says? "Command: Shout"))
  (check-true (says? "Changes command Greet Someone"))
  (check-true (says? #rx"^Key .*, which runs Greet Someone"))
  (about! 'service-slot 'picker)
  (check-true (says? #rx"^The part .picker. does this work now[.]$"))
  (about! 'name '(rackmac/text . rope->string))
  (check-true (says? "A part can use it after (require rackmac/text).")))

(test-case "what a part made is gone from the window when the part ends"
  (about! 'command 'greet)
  (end-part! words-part)
  (until "the window to follow" (lambda () (not (says? #rx"changes what it does"))))
  (check-true (says? #rx"^The part .greeter. made it")))

(test-case "every thing has a title, and can be explained"
  (define all (things))
  (check-true (> (length all) 300))
  (for ([kind '(command key setting part name service-slot panel document-kind)])
    (check-true (and (findf (lambda (t) (eq? (thing-kind t) kind)) all) #t) (symbol->string kind)))
  (check-equal? (length all) (length (remove-duplicates all)))
  ;; one of each kind, and every command
  (for ([t (in-list (append (remove-duplicates all #:key thing-kind) (filter (lambda (t) (eq? (thing-kind t) 'command)) all)))])
    (check-true (string? (thing-title t)))
    (check-not-exn (lambda () (about! (thing-kind t) (thing-key t))) (thing-title t))))

(test-case "it is found by typing"
  (run! #f 'what-does-this-do)
  (turns)
  (until "the picker" (lambda () (pair? (find-all shell #:role 'dialog))))
  (type-text! shell "greet someone")
  (turns)
  (press! shell 'enter)
  (turns)
  (check-true (says? "Greet Someone"))
  (check-true (says? #rx"named greet in a program")))
