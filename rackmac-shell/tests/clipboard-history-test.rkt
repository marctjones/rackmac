#lang racket/base
;; What was copied before, to paste again: the part clipboard-history and what tells it (copied.rkt; rackmac #901).
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" focus! window-content request-clipboard-text set-clipboard-text!)
         (only-in "../../rally/rally/grid.rkt" grid-view? grid-view-select!)
         (only-in "../../rally/rally/transfer.rkt" as-html as-text clip set-clipboard!)
         (only-in "../../rally/rally/test.rkt" find-all press! [type! type-in!])
         (only-in "../../rally/rally/editor.rkt" selection-single)
         (only-in "../../rally/rally/element.rkt" element-descendants)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../keys.rkt" "../menus.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(define note (open-file! (put! "a.txt" "one two three")))
(turns 40)
(define mod (if (eq? (system-type) 'macosx) 'meta 'control))
(define (press . keys) (press! shell keys) (turns 30))
(define (select! from to) (update-view! note #:selection (selection-single from to)) (turns))
(define (offered)
  (define ctx (make-context (current-workspace) #:view note))
  (define c (entry-value (resolve 'command 'paste-earlier (context-scope ctx))))
  (and ((command-applies c) ctx) (for/list ([t ((presentation-type-candidates (argument-type (first (command-arguments c)))) ctx)]) t)))

(test-case "each text that is copied is kept once, the newest first, wherever it is copied"
  (check-false (offered))
  (select! 0 3)
  (press mod #\c)
  (check-equal? (offered) '("one"))
  (select! 4 7)
  (press mod #\c)
  (set-clipboard! (clip (as-html "<b>x</b>") (as-text "x\ny")))
  (set-clipboard! (clip (as-html "<b>only</b>")))
  (set-clipboard-text! "")
  (turns)
  (check-equal? (offered) '("x\ny" "two" "one"))
  (select! 0 3)
  (press mod #\c)
  (check-equal? (offered) '("one" "x\ny" "two")))

(test-case "the key lists them, and the one that is chosen takes the place of what is selected, as one step"
  (select! 8 13)
  (press mod 'shift #\v)
  (until "the list" (lambda () (pair? (find-all shell #:name #rx"^x"))))
  (type-in! shell "tw")
  (turns 30)
  (press 'enter)
  (until "the text" (lambda () (equal? (text-in note) "one two two")))
  (run! note 'undo)
  (check-equal? (text-in note) "one two three")
  (define now #f)
  (request-clipboard-text (lambda (t) (set! now t)))
  (turns)
  (check-equal? now "one" "the clipboard is as it was"))

(test-case "a table takes it at its cell"
  (define sheet (open-file! (put! "b.csv" "a,b\nc,d\n")))
  (turns 60)
  (define grid (findf grid-view? (element-descendants (window-content shell))))
  (focus! grid)
  (grid-view-select! grid '(cell 1 1))
  (turns)
  (press mod 'shift #\v)
  (until "the list" (lambda () (pair? (find-all shell #:name #rx"^x"))))
  (type-in! shell "on")
  (turns 30)
  (press 'enter)
  (until "the cell" (lambda () (equal? (text-in sheet) "a,b\nc,one\n"))))

(test-case "no more than thirty are kept, and all are forgotten when that is asked for"
  (for ([i 40]) (set-clipboard-text! (number->string i)))
  (turns 60)
  (check-equal? (offered) (for/list ([i (in-range 39 9 -1)]) (number->string i)))
  (run! note 'forget-copied)
  (check-false (offered)))

(test-case "when a part's list of what to choose from fails, the person is told, and a right click still has its menu"
  (define p
    (load-approved!
     (part-folder 'choosy '((needs)) '(require rackmac/shell) '(provide start)
                  '(define (start grants)
                     (register! 'command 'choose-it
                                (make-command 'choose-it (lambda (ctx v) (void)) #:title "Choose It" #:help "Chooses."
                                              #:arguments (list (make-argument 'v (one-of-type "thing" (lambda (ctx) (error "There is nothing to choose from.")))))))
                     (register! 'menu-item 'choose-it (menu-item '(choices choose-it) 'context 1 1))))))
  (define running (run-command-evt 'choose-it (make-context (current-workspace) #:view note)))
  (until "it to end" (lambda () (sync/timeout 0 running)))
  (turns)
  (check-true (ormap (lambda (m) (regexp-match? #rx"nothing to choose from" m)) (messages)) (format "~s" (messages)))
  (check-true (> (length (context-menu-for note)) 3))
  (end-part! p))
