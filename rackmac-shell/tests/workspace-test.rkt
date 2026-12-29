#lang racket/base
;; The window's workspace follows the documents: carets, what is computed from them, and whether they are saved.
(require "isolated.rkt" rackunit "../../rackmac-kernel/tests/support.rkt" "../../rackmac-kernel/main.rkt" "../commands.rkt" "../workspace.rkt"
         (only-in "../../rally/rally/dock.rkt" dock-apply dock-find dock-layout dock-layout-center dock-move-tab-edit dock-panes dock-split-edit dock-tabs dock-tabs?)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-mark decoration-set decoration-set->list sel-range-head selection-cursor selection-main))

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

;; As a tab is closed: the window lets go first, and the service after (#1027).
(test-case "nothing of a closed document that a command changed stays in memory"
  (define d (show! "hello" 5))
  (define before (make-weak-box (document-record-value (record d))))
  (check-equal? (run! (* 10 d) 'edit-text '((5 5 "!")) (document-record-version (record d))) 'done)
  (change-workspace! (close-change d))
  (close! d)
  ;; Repeat keeps the last command as it was, so another one is run.
  (define other (show! "other" 0))
  (check-equal? (run! (* 10 other) 'edit-text '((0 0 "an")) (document-record-version (record other))) 'done)
  (collect-garbage)
  (check-false (weak-box-value before)))

(test-case "a closed document takes its views with it"
  (define d (show! "x" 0))
  (close! d)
  (check-false (record d))
  (check-false (view-of (current-workspace) (* 10 d))))

;; ---- the steps, each on the value alone -------------------------------------------------------------

(test-case "opening, focusing, splitting, moving and closing change the value they are given, and only in what they are for"
  (define one (show! "one" 0))
  (define two (show! "two" 0))
  (define w (current-workspace))
  (define version (workspace-version w))
  (define-values (view-1 view-2) (values (* 10 one) (* 10 two)))
  (define focused ((focus-change view-1) w))
  (check-equal? (workspace-focus focused) view-1)
  (define together (dock-layout (dock-tabs (list view-1 view-2))))
  (define split (dock-apply together (dock-split-edit view-2 (dock-find together view-2) 'end)))
  (define after ((layout-change split) focused))
  (check-equal? (dock-panes (workspace-layout after)) (list view-1 view-2))
  (check-false (dock-tabs? (dock-layout-center (workspace-layout after))) "it is split")
  (define moved ((layout-change (dock-apply split (dock-move-tab-edit view-2 (dock-find split view-1) 0))) after))
  (check-equal? (dock-panes (workspace-layout moved)) (list view-2 view-1))
  (check-eq? (workspace-documents moved) (workspace-documents w) "the documents are what they were")
  (define closed ((close-change one) moved))
  (check-false (workspace-document closed one))
  (check-false (workspace-focus closed) "the focus was in a view of it")
  (check-true (and (workspace-document closed two) #t))
  (check-eq? (current-workspace) w "nothing of this is what the window shows")
  (check-equal? (workspace-version (current-workspace)) version))

(test-case "when one of several steps fails none is made"
  (define d (show! "one" 0))
  (define w (current-workspace))
  (for ([bad (list (focus-change 999999) (open-change 999999 #f) (view-change 5 (make-view-state 999999)))])
    (check-exn exn:fail? (lambda () (change-workspace! (focus-change (* 10 d)) bad))))
  (check-eq? (current-workspace) w))
