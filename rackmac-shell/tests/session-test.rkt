#lang racket/base
;; The session (session.rkt, rackmac #945): after Rackmac was closed or killed the files, tabs, splits and places are as they were,
;; and what cannot come back does not stop the rest.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path
         (only-in "../../rally/rally/main.rkt" dock-apply dock-find dock-layout-center dock-select-edit dock-selected? dock-split-axis dock-split-children
                  dock-split-edit dock-tabs-panes dock-tabs? document-path setting signal-peek signal-set!)
         (only-in "../../rally/rally/editor.rkt" sel-range-anchor sel-range-head selection-ranges selection-single)
         (only-in "../../rally/rally/test.rkt" headless-close-box!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../session.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)

(define (name-of view) (path->string (file-name-from-path (signal-peek (document-path (file-of view))))))
(define (view-named name) (findf (lambda (view) (equal? (name-of view) name)) (open-views)))
(define (names) (sort (map name-of (open-views)) string<?))
(define (layout) (shown-layout (current-workspace)))
;; The documents' part of the layout, by the names of the files.
(define (arrangement)
  (let shape ([n (dock-layout-center (layout))])
    (if (dock-tabs? n) (map name-of (dock-tabs-panes n)) (cons (dock-split-axis n) (map shape (dock-split-children n))))))
(define (focused) (let ([view (workspace-focus (current-workspace))]) (and view (name-of view))))
(define (selected view)
  (define s (view-state-selection (view-of (current-workspace) view)))
  (for/list ([r (in-list (selection-ranges s))]) (cons (sel-range-anchor r) (sel-range-head r))))

(define (open-three!)
  (close-all!)
  (for ([name '("a.txt" "b.txt" "c.txt")]) (open-file! (put! name (format "the text of ~a, long enough" name)))))
;; The person closes the window, something happens, and Rackmac starts again.
(define (close-and-start! [meanwhile void])
  (define shell (open-shell!))
  (turns)
  (headless-close-box! shell)
  (turns)
  (check-equal? (open-views) '() "the window took its documents with it")
  (meanwhile)
  (restore-session!)
  (turns))

(test-case "the files come back in their tabs and splits, with the focus and what was selected"
  (open-three!)
  (define b (view-named "b.txt"))
  (define a (view-named "a.txt"))
  (change-workspace! (layout-change (dock-apply (layout) (dock-split-edit b (dock-find (layout) b) 'end))))
  (change-workspace! (layout-change (dock-apply (layout) (dock-select-edit a))) (focus-change a))
  (update-view! a #:selection (selection-single 4 8))
  (define before (arrangement))
  (check-equal? (first before) 'horizontal "it is split")
  (close-and-start!)
  (check-equal? (arrangement) before)
  (check-equal? (focused) "a.txt")
  (check-equal? (selected (view-named "a.txt")) '((4 . 8)))
  (check-true (dock-selected? (layout) (view-named "a.txt")))
  (check-equal? (filter unsaved? (open-views)) '()))

(test-case "the scroll of a long text comes back"
  (close-all!)
  (define view (open-file! (put! "long.txt" (apply string-append (for/list ([i (in-range 2000)]) (format "line ~a\n" i))))))
  (define (scroll) (view-state-scroll (view-of (current-workspace) (view-named "long.txt"))))
  (void (open-shell!))
  (turns)
  (define line-100 790)    ; where it starts: a view scrolls to the start of a line
  (update-view! view #:scroll line-100)
  (close-and-start!)
  (check-equal? (scroll) line-100))

(test-case "a file that is gone is left out, and the others come back"
  (open-three!)
  (close-and-start! (lambda () (delete-file (file "b.txt"))))
  (check-equal? (names) '("a.txt" "c.txt"))
  (check-equal? (arrangement) '("a.txt" "c.txt")))

(test-case "a file that became shorter comes back without the selection that it has no room for"
  (open-three!)
  (define a (view-named "a.txt"))
  (change-workspace! (focus-change a))
  (update-view! a #:selection (selection-single 10 20))
  (close-and-start! (lambda () (put! "a.txt" "short")))
  (check-equal? (names) '("a.txt" "b.txt" "c.txt"))
  (check-equal? (text-in (view-named "a.txt")) "short")
  (check-equal? (selected (view-named "a.txt")) '((0 . 0))))

;; What the settings keep of the session, and a session as it is written (session.rkt).
(define saved (setting 'session #f))
(struct session (layout focus places) #:prefab)

(test-case "a session whose layout another version wrote opens its files"
  (open-three!)
  (close-and-start! (lambda ()
                      (define s (signal-peek saved))
                      (signal-set! saved (session '(another-way-to-say-it 1 2) (session-focus s) (session-places s)))))
  (check-equal? (names) '("a.txt" "b.txt" "c.txt")))

(test-case "a session that is nothing this version knows opens nothing and stops nothing"
  (open-three!)
  (close-and-start! (lambda () (signal-set! saved (session #f #f 'no-places))))
  (check-equal? (open-views) '())
  ;; what is recovered after it asks for the place its file had
  (restore-place! (open-file! (file "a.txt")))
  (check-equal? (names) '("a.txt")))

(test-case "a session with places that this version does not know opens the files of the others"
  (open-three!)
  (close-and-start! (lambda ()
                      (define s (signal-peek saved))
                      (signal-set! saved (session (session-layout s) (session-focus s) (cons '(place 1 "x") (session-places s))))))
  (check-equal? (names) '("a.txt" "b.txt" "c.txt")))

;; ---- another part for the session -------------------------------------------------------------------

(define (closed-with id keep)
  (open-three!)
  (with-provider 'session id `(#:keep ,keep #:bring-back (lambda (places) places)) #:before '((require rackmac/shell))
    (lambda () (close-and-start!)))
  (names))
(define all '("a.txt" "b.txt" "c.txt"))

(test-case "a part may leave files out"
  (check-equal? (length (closed-with 'keeps-one '(lambda (places) (list (car places))))) 1))
(test-case "when the session's part fails every file is kept"
  (check-equal? (closed-with 'fails '(lambda (places) (error "no"))) all))
(test-case "when the session's part never answers every file is kept"
  (check-equal? (closed-with 'never-answers '(lambda (places) (let loop () (loop)))) all))
(test-case "when the session's part answers something else every file is kept"
  (check-equal? (closed-with 'answers-nonsense '(lambda (places) "none")) all))
(test-case "a part cannot add a file"
  (define secret (path->string (put! "secret.txt" "not asked for")))
  (check-equal? (closed-with 'adds-one `(lambda (places) (cons (place 999 ,secret '((0 . 0)) 0 #f) places))) all)
  (check-equal? (closed-with 'swaps-one `(lambda (places) (cons (place (place-view (car places)) ,secret '((0 . 0)) 0 #f) (cdr places))))
                '("b.txt" "c.txt")))

;; ---- a run that was killed --------------------------------------------------------------------------

(test-case "the files of a run that was killed are open at the next start, which is no safe mode"
  (define somebody (build-path test-temp-dir "killed"))
  (define paths (for/list ([name '("one.txt" "two.txt")]) (path->string (put! name name))))
  (apply run-until-ready somebody "session" paths)
  (check-equal? (run-until-ready somebody "again") (list #f paths '())))
