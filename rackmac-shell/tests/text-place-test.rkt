#lang racket/base
;; Go to Line, Word Count, and what the status line says of the caret and the selection (rackmac #897).
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/editor.rkt" sel-range-head selection-main selection-single)
         (only-in "../../rally/rally/test.rkt" click! find-all)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../text-place.rkt" "../window.rkt" "../workspace.rkt")

(test-case "what counts as a word, a character and a paragraph"
  (check-equal? (count-text "") (counts 0 0 0 0))
  (check-equal? (count-text "# Don\u2019t stop\n\n- one\n- two 3\n") (counts 5 24 19 2))
  (check-equal? (counts-words (count-text "\u6771\u4EAC tower")) 3)
  (check-equal? (counts-paragraphs (count-text "a\nb\n\nc" #:lines? #t)) 3)
  (check-equal? (counts-paragraphs (count-text "a\r\nb\r\n\r\nc")) 2)
  (check-equal? (counts-words (count-text (make-string 100000 #\-))) 0))

(start-shell!)
(define shell (open-shell!))
(turns)
(define (caret view) (sel-range-head (selection-main (view-state-selection (view-of (current-workspace) view)))))
(define (button-named name) (find-all shell #:name name #:role 'button))

(test-case "Go to Line, whose last line is as far as it goes"
  (define view (open-file! (put! "lines.txt" "one\ntwo\nthree")))
  (run! view 'go-to-line 2) (turns)
  (check-equal? (caret view) 4)
  (run! view 'go-to-line 99) (turns)
  (check-equal? (caret view) 8)
  (check-exn #rx"number of a line" (lambda () (run! view 'go-to-line 0)))
  (until "the place" (lambda () (pair? (button-named "Ln 3, Col 1"))))
  (close-all!))

(test-case "the words of what is selected stand in the status line, and a click counts more"
  (define view (open-file! (put! "count.md" "---\ntitle: Not counted\n---\none two three\n")))
  (define at (- (string-length (text-in view)) 14))
  (update-view! view #:selection (selection-single at (+ at 7)))
  (until "the words" (lambda () (pair? (button-named "2 words"))))
  (answering "OK" (click! (first (button-named "2 words"))) (turns))
  (check-equal? asked '("What is selected"))
  (update-view! view #:selection (selection-single at at))
  (until "no words" (lambda () (null? (button-named "2 words"))))
  (answering "OK" (run! view 'word-count) (turns))
  (check-equal? asked '("This document"))
  (close-all!))
