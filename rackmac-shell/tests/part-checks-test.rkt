#lang racket/base
;; Check This Part (rackmac #685), with the part of the guide, as one uses it.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/runtime-path racket/string
         (only-in "../../rally/rally/editor.rkt" selection-main sel-range-from sel-range-to)
         (only-in "../../rally/rally/test.rkt" click! find)
         "../../rackmac-kernel/main.rkt" "../approvals.rkt" "../files.rkt" "../panel.rkt" (only-in "../entries.rkt" panel-item-value) "../part-checks.rkt" "../parts.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(void (open-shell!))
(turns)
(define-runtime-path guide "../../docs/guide/parts/checked")
(define at (build-path (parts-folder) "checked"))
(make-directory* (parts-folder))
(copy-directory/files guide at)
(delete-directory/files (build-path at "compiled") #:must-exist? #f)
(define program (open-file! (build-path at "main.rkt")))

;; Runs the checks of the part as its file is now, which is allowed when that is asked.
(define (check-now! enough?)
  (check-equal? (run! program 'check-this-part) 'done)
  (until "the question" asking-window)
  (click! (find (asking-window) #:role 'button #:name "Allow and Turn On"))
  (until "the results" (lambda () (let ([now (part-checked)]) (and now (enough? (cdr now)))))))
(define (change-program! old new)
  (define place (caar (regexp-match-positions (regexp-quote old) (text-in program))))
  (check-equal? (run! program 'edit-text (list (list place (+ place (string-length old)) new))) 'done))

(test-case "the checks of the guide's part are right, and their documents are gone afterwards"
  (define before (hash-count (workspace-documents (current-workspace))))
  (check-now! pair?)
  (check-equal? (part-checked) '(checked ("takes the spaces at the ends of lines away" . #f) ("changes only what is selected" . #f)))
  (until "the message" (lambda () (member "The part \u201Cchecked\u201D does what is expected of it: 2 checks." (messages))))
  (until "the documents to be gone" (lambda () (= before (hash-count (workspace-documents (current-workspace))))))
  (check-equal? (open-views) (list program)))

(test-case "what is wrong is said, and leads to the check; the part stays on"
  (change-program! "\"\\n\")) \" \"" "\"\\n\")) \"-\"")
  (check-now! (lambda (its) (andmap cdr its)))
  (check-equal? (part-checked)
                '(checked ("takes the spaces at the ends of lines away" . "It is \"one-two\" and should be \"one two\".")
                          ("changes only what is selected" . "It is \"a-b\\nc\" and should be \"a b\\nc\".")))
  (until "the message" (lambda () (member "The part \u201Cchecked\u201D: 2 of 2 checks are wrong." (messages))))
  (define row (panel-item-value (cadr ((panel-content (panel-named 'part-checks)) (make-context (current-workspace))))))
  (check-equal? (run! #f 'open-part-check row) 'done)
  (turns)
  (define main (selection-main (view-state-selection (hash-ref (workspace-views (current-workspace)) program))))
  (check-equal? (substring (text-in program) (sel-range-from main) (sel-range-to main)) "\"changes only what is selected\"")
  (for ([_ (in-range 6)]) (run! program 'check-this-part) (turns 60))
  (check-not-false (registry-lookup 'command 'join-lines) "checks that are wrong turn no part off"))

(test-case "a command that fails, or that is not there, is a check that is wrong and says why"
  (change-program! "(command-check 'join-lines" "(command-check 'no-such-command")
  (change-program! "(expect (joined \"\") \"\")" "(car '())")
  (check-now! (lambda (its) (regexp-match? #rx"no-such-command" (or (cdr (cadr its)) ""))))
  (check-true (string? (cdr (car (cdr (part-checked)))))))
(close-all!)
