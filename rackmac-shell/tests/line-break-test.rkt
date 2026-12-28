#lang racket/base
;; What Enter does in a kind of text that has a say in it (the registry kind line-break, commands.rkt): one step of undo, and still a line break where there is nothing to say or it fails.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rackmac-kernel/part/text.rkt" document-text rope->string)
         "../../rackmac-kernel/main.rkt" "../entries.rkt" "../files.rkt" "../workspace.rkt")
(start-shell!)
(define (quote-break record at)
  (define text (substring (rope->string (document-text (document-record-value record))) 0 at))
  (cond [(regexp-match? #rx"!$" text) (error "no")]
        [(regexp-match? #rx"(?:^|\n)> [^\n]+$" text) (line-break (list (list at at "\n> ")) (+ at 3) "Next Quote")]
        [else #f]))
(void (register! 'line-break 'quotes quote-break #:scope (in-kind 'text)))
(define view #f)
(define (open! name content)
  (define path (put! name content))
  (open-file! path)
  (until "the text" (lambda () (pair? (open-views))))
  (set! view (last (open-views))))
(define (enter! at) (check-equal? (run! view 'edit-text (list (list at at "\n"))) 'done) (turns))

(test-case "its edits go in place of the line break, as one step of undo"
  (open! "one.txt" "> a")
  (enter! 3)
  (check-equal? (text-in view) "> a\n> ")
  (run! view 'undo)
  (turns)
  (check-equal? (text-in view) "> a"))
(test-case "where it has nothing to say, and where it fails, Enter is a line break"
  (open! "two.txt" "a\n> b!")
  (enter! 1)
  (check-equal? (text-in view) "a\n\n> b!")
  (enter! 7)
  (check-equal? (text-in view) "a\n\n> b!\n"))
(test-case "only a single line break asks it"
  (open! "three.txt" "> a")
  (check-equal? (run! view 'edit-text (list (list 3 3 "\n\n"))) 'done)
  (turns)
  (check-equal? (text-in view) "> a\n\n"))
