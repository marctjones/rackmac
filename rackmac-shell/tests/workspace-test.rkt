#lang racket/base
;; The window's workspace follows the documents: carets, what is computed from them, and whether they are saved.
(require "isolated.rkt" rackunit "../../rackmac-kernel/tests/support.rkt" "../../rackmac-kernel/main.rkt" "../commands.rkt" "../workspace.rkt"
         (only-in "../../rally/editor.rkt" decoration-from decoration-mark decoration-set decoration-set->list sel-range-head selection-cursor selection-main))

;; Requiring the shell's workspace registers it after the stand-in of support.rkt, so the kernel asks this one.
(define (show! string . carets)
  (define d (open! string))
  (change-workspace! (open-change d #f))
  (for ([at (in-list carets)] [i (in-naturals)]) (change-workspace! (view-change (+ (* 10 d) i) (make-view-state d #:selection (selection-cursor at)))))
  d)
(define (caret d i) (sel-range-head (selection-main (view-state-selection (view-of (current-workspace) (+ (* 10 d) i))))))
(define (record d) (workspace-document (current-workspace) d))

(test-case "every view's caret moves with the text, and Undo puts it where something changed"
  (define d (show! "hello" 2 5))
  (insert! d 3 "XX")
  (check-equal? (list (caret d 0) (caret d 1)) '(2 7))
  (undo! d)
  (check-equal? (list (caret d 0) (caret d 1)) '(3 3)))

(test-case "a decoration moves with the text until it is computed again, also past changes made meanwhile"
  (define d (show! "one two" 0))
  (define marks (decoration-set (list (decoration-mark 4 7 (hasheq)))))
  (define (from) (decoration-from (car (decoration-set->list (hash-ref (document-record-derived (record d)) 'marks)))))
  (define asked (document-record-version (record d)))
  (insert! d 0 "ab")
  (change-workspace! (derived-change d asked 'marks marks))
  (check-equal? (from) 6)
  (insert! d 0 "c")
  (check-equal? (from) 7))

(test-case "a document is modified by an edit, not by a change in the background, and saved by a mark"
  (define d (show! "x" 0))
  (check-false (document-modified? (record d)))
  (insert! d 0 "a" #:note (hasheq 'purpose 'background))
  (check-false (document-modified? (record d)))
  (insert! d 0 "a")
  (check-true (document-modified? (record d)))
  (change-workspace! (saved-change d (document-record-content-version (record d))))
  (check-false (document-modified? (record d))))

(test-case "Undo and Redo that come to what was saved leave nothing to save"
  (define d (show! "one" 0))
  (define (modified?) (document-modified? (record d)))
  (insert! d 3 " two")
  (check-true (modified?))
  (undo! d)
  (check-false (modified?) "back to what was opened")
  (insert! d 3 " three")
  (change-workspace! (saved-change d (document-record-content-version (record d))))
  (insert! d 0 "zero ")
  (undo! d)
  (check-false (modified?) "back to what was saved")
  (undo! d)
  (check-true (modified?) "and past it")
  (insert! d 0 "x" #:note (hasheq 'purpose 'background))
  (check-true (modified?)))

(test-case "a text of the same length as what was saved is not taken for it"
  (define d (show! "one" 0))
  (insert! d 3 "a")
  (change-workspace! (saved-change d (document-record-content-version (record d))))
  (undo! d)
  (insert! d 3 "b")
  (insert! d 0 "z")
  (undo! d)
  (check-true (document-modified? (record d))))

(test-case "typing for an older version is moved past what came after"
  (define d (show! "hello" 5))
  (define old (document-record-version (record d)))
  (insert! d 0 ">> ")
  (check-equal? (run! (* 10 d) 'edit-text '((5 5 "!")) old) 'done)
  (check-equal? (text-now d) ">> hello!"))

(test-case "a closed document takes its views with it"
  (define d (show! "x" 0))
  (close! d)
  (check-false (record d))
  (check-false (view-of (current-workspace) (* 10 d))))
