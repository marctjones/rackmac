#lang racket/base
;; The session (session.rkt, rackmac #945): after Rackmac was closed or killed the files, tabs, splits and places are as they were,
;; and what cannot come back does not stop the rest.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path
         (only-in "../../rally/rally/main.rkt" setting signal-peek signal-set!)
         (only-in "../../rally/rally/dock.rkt" dock-apply dock-find dock-layout-center dock-select-edit dock-selected? dock-split-axis dock-split-children dock-split-edit dock-tabs-panes dock-tabs?)
         (only-in "../../rally/rally/documents.rkt" document-path)
         (only-in "../../rally/rally/editor.rkt" sel-range-anchor sel-range-head selection-ranges selection-single)
         (only-in "../../rally/rally/test.rkt" headless-close-box!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" (only-in "../outline.rkt" headings-in) "../session.rkt" "../window.rkt" "../workspace.rkt")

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

(define folding-note "# One\nfirst\n## Under\nsecond\n\n# Two\nthird\n")
(define (folds name) (for/list ([f (in-list (view-state-folds (view-of (current-workspace) (view-named name))))]) (cons (fold-from f) (fold-to f))))
(define (collapse-one!)
  (close-all!)
  (define view (open-file! (put! "folds.md" folding-note)))
  (open-file! (put! "a.txt" "the text of a"))
  (until "the outline" (lambda () (= 3 (length (headings-in (current-workspace) view)))))
  (update-view! view #:selection (selection-single 0 0))
  (check-equal? (run! view 'collapse-section) 'done)
  (turns)
  (folds "folds.md"))

(test-case "a section that was collapsed is so after a restart, and can be expanded"
  (define before (collapse-one!))
  (check-equal? (length before) 1)
  (close-and-start!)
  (check-equal? (folds "folds.md") before)
  (check-false (unsaved? (view-named "folds.md")))
  (check-equal? (run! (view-named "folds.md") 'expand-section) 'done)
  (turns)
  (check-equal? (folds "folds.md") '())
  (close-and-start!)
  (check-equal? (folds "folds.md") '() "what was expanded stays so"))

(test-case "nothing is collapsed in a file that something else changed, or by a setting that this version does not know"
  (for ([changed (list (string-append folding-note "more\n") (regexp-replace #rx"One" folding-note "Owl") (string-append "x" (substring folding-note 0 (sub1 (string-length folding-note)))))])
    (void (collapse-one!))
    (close-and-start! (lambda () (put! "folds.md" changed)))
    (check-equal? (text-in (view-named "folds.md")) changed)
    (check-equal? (folds "folds.md") '() changed))
  (define saved-folds (setting 'folds '()))
  (for ([odd (list '(1 (2) "x") (list (list 1 2 3)))])
    (void (collapse-one!))
    (close-and-start! (lambda () (signal-set! saved-folds odd)))
    (check-equal? (names) '("a.txt" "folds.md"))
    (check-equal? (folds "folds.md") '())))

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
