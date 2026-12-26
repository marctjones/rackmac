#lang racket/base
;; Quick Open (rackmac #898): a note in an added folder, found by its name and opened. Without a folder the command does not apply.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path
         (only-in "../../rally/rally/test.rkt" accessibility-node-name find-all handle-node press!)
         (prefix-in kit: (only-in "../../rally/rally/test.rkt" type!))
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../folders.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define mod (if (eq? (system-type) 'macosx) 'meta 'control))
(define (press . keys) (press! shell (if (null? (rest keys)) (first keys) keys)) (turns))
(define (typing s) (kit:type! shell s) (turns))
(define (there? name #:role [role #f]) (pair? (find-all shell #:name name #:role role)))
(define (picking?) (there? #f #:role 'dialog))
(define (offered) (for/list ([h (in-list (find-all shell #:role 'list-box-option))]) (accessibility-node-name (handle-node h))))

(define notes (build-path folder "Notes"))
(define (note . steps) (apply build-path notes steps))
(define (write! path words) (make-parent-directory* path) (call-with-output-file path #:exists 'truncate (lambda (out) (write-string words out))))
(write! (note "Plan.md") "# Plan\n")
(write! (note "Jo.md") "Jo\n")
(write! (note "Old" "Far.md") "Far\n")

(test-case "with no folder of notes Quick Open does not apply"
  (define c (entry-value (registry-lookup 'command 'quick-open)))
  (check-false ((command-applies c) (make-context (current-workspace) #:source 'menu))))

(void (choosing notes (run! #f 'add-notes-folder)))
(void (until "the notes" (lambda () (hash-has-key? (listed-notes) (path->string (note "Plan.md"))))))

(test-case "Quick Open finds a note by its name and opens it"
  (press mod 'shift #\o)
  (until "the picker" picking?)
  (check-equal? (sort (offered) string<?) '("Far" "Jo" "Plan"))
  (typing "far")
  (check-equal? (offered) '("Far"))
  (press 'enter)
  (define view (until "the note" (lambda () (view-of-file (note "Old" "Far.md")))))
  (check-true (and view #t))
  (check-false (picking?))
  (close-all!))
