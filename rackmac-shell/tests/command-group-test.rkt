#lang racket/base
;; A group of commands as a menu for the keyboard (rackmac #846): a part names it, and the letters, the digits and the choices come from what the commands declare.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" window-content window-root)
         (only-in "../../rally/rally/editor.rkt" text-view?)
         (only-in "../../rally/rally/element.rkt" element-descendants)
         (only-in "../../rally/rally/test.rkt" find-all press! root-focused root-text-input! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../command-group.rkt" "../files.rkt" "../recording.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell) (turns))
(define (key! k) (press! shell k) (frame!))
(define (shows? name) (pair? (find-all shell #:name name)))

(void
 (load-approved!
  (part-folder 'sorting '((needs)) '(require rackmac/shell rackmac/documents) '(provide start)
               '(define (order-type) (one-of-type "order" '("A to Z" "Z to A" "By length")))
               '(define said '())
               '(define (start _grants)
                  (define (its-order) (make-argument 'order (order-type) #:prompt "Order"))
                  (define (add! name title . arguments)
                    (register! 'command name (make-command name (lambda (_ctx . given) (set! said (cons (cons name given) said)) (void)) #:title title #:help "Does it."
                                                           #:arguments arguments)))
                  (add! 'sort-all "&Sort Lines" (its-order) (make-argument 'reverse boolean-type #:prompt "Backwards" #:optional? #t))
                  (add! 'sort-some "Sort &Some Lines" (its-order))
                  (register! 'command 'what-was-said (make-command 'what-was-said (lambda (_ctx) (report-said said) (void)) #:title "Said" #:help "Says it."))
                  (register! 'command-group 'sorting (command-group "Sorting" '(sort-all sort-some)))
                  (register! 'key-binding (key-chord "Mod+Alt+7") (invocation-template 'show-command-group '(sorting))))
               '(define (report-said all) (error 'said "~s" all)))))
(turns)
(define (said) (with-handlers ([exn:fail? exn-message]) (run! #f 'what-was-said) ""))

(define (open! name) (begin0 (open-file! (put! name "b\na\n")) (frame!)))

(test-case "a key opens it, a digit changes a choice, a letter runs the command with it"
  (define view (open! "one.txt"))
  (key! '(meta alt #\7))
  (check-true (shows? "Sorting"))
  (check-true (shows? "Sort Lines"))
  (check-true (shows? "A to Z"))
  (key! '(#\1))
  (check-true (shows? "Z to A"))
  (key! '(#\o))                     ; S is the first one's
  (check-false (shows? "Sorting"))
  (check-regexp-match #rx"[(]sort-some \"Z to A\"[)]" (said))
  (check-pred text-view? (root-focused (window-root shell))))

(test-case "what was chosen comes back for the document and its folder, and a choice that may be left out is"
  (open! "two.txt")
  (key! '(meta alt #\7))
  (check-true (shows? "Z to A"))
  (key! '(#\1))
  (key! '(#\s))
  (check-regexp-match #rx"[(]sort-all \"By length\" #f[)]" (said))
  (key! '(meta alt #\7))
  (key! '(#\2))
  (key! '(#\s))
  (check-regexp-match #rx"[(]sort-all \"By length\" #t[)]" (said)))

(test-case "Escape closes it and runs nothing; a command that does not apply has its letter and does nothing"
  (define view (open! "three.txt"))
  (define before (said))
  (key! '(meta alt #\7))
  (key! '(escape))
  (check-false (shows? "Sorting"))
  (check-equal? (said) before)
  (key! '(meta alt #\r))
  (check-true (shows? "Recording"))
  (key! '(#\s))                     ; Stop Recording, with nothing recorded
  (check-true (shows? "Recording"))
  (key! '(#\r))
  (check-true (recording?))
  (run-from-window! view 'stop-recording)
  (check-false (recording?)))
