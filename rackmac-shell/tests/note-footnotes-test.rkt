#lang racket/base
;; Footnotes in a note (rackmac #963), in the window without one on the screen: they are put in, and followed.
(require "isolated.rkt" "support.rkt" rackunit
         (only-in "../../rally/rally/editor.rkt" sel-range-from selection-main selection-single)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../links.rkt" "../entries.rkt" "../workspace.rkt")

(start-shell!)
(define (open-note! text) (open-file! (put! "note.md" text)))
(define (caret view) (sel-range-from (selection-main (view-state-selection (view-of (current-workspace) view)))))
(define (at! view place) (update-view! view #:selection (selection-single place place)))

(test-case "a footnote gets the next number, and its words go to the end, each on its line"
  (define view (open-note! "One two.\n"))
  (at! view 3)
  (check-equal? (run! view 'insert-footnote) 'done)
  (check-equal? (text-in view) "One[^1] two.\n\n[^1]: \n")
  (check-equal? (caret view) 20)
  (at! view 11)
  (check-equal? (run! view 'insert-footnote) 'done)
  (check-equal? (text-in view) "One[^1] two[^2].\n\n[^1]: \n[^2]: \n")
  (check-equal? (caret view) 31)
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (text-in view) "One[^1] two.\n\n[^1]: \n")
  (close-all!))

(test-case "at the end of a note, and in one with the line ends of Windows"
  (define view (open-note! "One"))
  (at! view 3)
  (check-equal? (run! view 'insert-footnote) 'done)
  (check-equal? (text-in view) "One[^1]\n\n[^1]: \n")
  (check-equal? (caret view) 15)
  (define windows (open-file! (put! "windows.md" "One\r\nTwo\r\n")))
  (at! windows 1)
  (check-equal? (run! windows 'insert-footnote) 'done)
  (check-equal? (text-in windows) "O[^1]ne\r\nTwo\r\n\r\n[^1]: \r\n")
  (close-all!))

(test-case "a number says its words, and leads to them and back"
  (define view (open-note! "One[^x] two.\n\n[^x]: The *words*\n"))
  (define (link place) (link-in-view (current-workspace) view place))
  (until "the link" (lambda () (link 4)))
  (check-equal? (list (document-link-from (link 4)) (document-link-to (link 4)) (document-link-target (link 4))) '(3 7 "The words"))
  (check-false (link 8))
  (at! view 7)
  (check-equal? (run! view 'go-to-footnote) 'done)
  (check-equal? (caret view) 20)
  (until "the jump to be kept" (lambda () (eq? (run! view 'go-back) 'done)))
  (until "the place before" (lambda () (= (caret view) 7)))
  (check-equal? (run! view 'go-to-footnote 15) 'done)
  (check-equal? (caret view) 3)
  (close-all!))
