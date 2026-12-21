#lang racket/base
;; Panel descriptions (rackmac/panel.rkt) and their renderer on Rackmac's own controls (rackmac/ui/panel-view.rkt):
;; the registry and its unloading, the text a view projects, and a panel-view% driven headless --
;; rows, the detail and note, actions enabled by the selection, the selection kept across a
;; refresh, Find, Select All, the default action on Return, and hooks removed on dispose.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "../rackmac/buffer-caret.rkt" buffer-text))
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/buffer-api.rkt" buffer-length replace-range!))
(require rackunit racket/class racket/gui/base racket/list racket/string
         "../rackmac/panel.rkt" "../rackmac/hook.rkt" "../rackmac/owner.rkt"
         "../rackmac/projection.rkt" "../rackmac/ui/panel-view.rkt")

(test-case "a view checks its parts"
  (check-exn exn:fail:contract? (lambda () (table-view #:columns '() #:rows (lambda () '()))))
  (check-exn exn:fail:contract? (lambda () (list-view #:rows '())))
  (check-exn exn:fail:contract? (lambda () (list-view #:rows (lambda () '()) #:refresh-on '("x"))))
  (check-exn exn:fail:contract? (lambda () (row 'k '(1 2))))
  (check-equal? (view-kind (list-view #:rows (lambda () '()) #:title "T")) 'list)
  (check-equal? (view-columns (list-view #:rows (lambda () '()) #:title "T")) '("T")))

(test-case "rows flatten in display order; a line is its cells joined by a tab, indented by depth"
  (define rs (list (row 'a '("Alpha" "1"))
                   (row 'b '("Beta" "2") #:children (list (row 'b1 '("Beta one" "3"))))))
  (check-equal? (map (lambda (d+r) (cons (car d+r) (row-key (cdr d+r)))) (flatten-rows rs))
                '((0 . a) (0 . b) (1 . b1)))
  (check-equal? (view-lines (tree-view #:columns '("Name" "N") #:rows (lambda () rs)))
                '("Alpha\t1" "Beta\t2" "  Beta one\t3")))

(define (a-view) (list-view #:rows (lambda () '())))

(test-case "registering, replacing and unloading a panel"
  (define changes 0)
  (define (count!) (set! changes (add1 changes)))
  (add-hook! 'panels-changed count!)
  (define ext (make-extension "panels"))
  (parameterize ([current-extension ext])
    (register-panel! 'test-reg #:title "First" #:view (a-view)))
  (check-equal? (panel-title (find-panel 'test-reg)) "First")
  (check-not-false (memq (find-panel 'test-reg) (panels-for-place 'right)))
  (register-panel! 'test-reg #:title "Second" #:view (a-view))     ; replaces, keeps its place
  (check-equal? (panel-title (find-panel 'test-reg)) "Second")
  (check-equal? (length (filter (lambda (p) (eq? (panel-name p) 'test-reg)) (all-panels))) 1)
  (unregister-panel! 'test-reg)
  (check-false (find-panel 'test-reg))
  (parameterize ([current-extension ext])
    (register-panel! 'test-ext #:title "Extension's" #:view (a-view)))
  (unload-extension! ext)
  (check-false (find-panel 'test-ext) "an extension's panel unloads with it")
  (check-true (>= changes 4))
  (remove-hook! 'panels-changed count!))

(test-case "a panel goes in a known place, with a view and actions"
  (check-exn exn:fail:contract? (lambda () (register-panel! 'bad #:title "x" #:place 'left #:view (a-view))))
  (register-panel! 'test-side #:title "Side" #:place 'sidebar #:view (a-view))
  (check-not-false (memq (find-panel 'test-side) (panels-for-place 'sidebar)) "the Library sidebar is a place")
  (unregister-panel! 'test-side)
  (check-exn exn:fail:contract? (lambda () (panel-action "x" void #:shown? (lambda (r) #t))) "#:shown? is a thunk")
  (check-exn exn:fail:contract? (lambda () (register-panel! 'bad #:title "x" #:view 'nope)))
  (check-exn exn:fail:contract? (lambda () (register-panel! 'bad #:title "x" #:view (a-view) #:actions '(1))))
  (check-false (find-panel 'bad)))

(test-case "define-panel records where it was written"
  (define-panel test-site #:title "Site" #:view (a-view))
  (define site (panel-site (find-panel 'test-site)))
  (check-true (srcloc? site))
  (check-regexp-match #rx"panel-test[.]rkt$" (format "~a" (srcloc-source site)))
  (check-true (exact-positive-integer? (srcloc-line site)))
  (unregister-panel! 'test-site))

;; ---- the renderer ---------------------------------------------------------------------------

(define rows-now
  (list (row 'a '("Alpha" "1") 'A)
        (row 'b '("Beta" "2") 'B #:children (list (row 'b1 '("Beta one" "3") 'B1)))))
(define selected-log '())
(define ran '())
(define p
  (register-panel! 'test-view
                   #:title "Things"
                   #:view (tree-view #:columns '("Name" "N")
                                     #:rows (lambda () rows-now)
                                     #:detail (lambda (r) (format "detail ~a" (row-data r)))
                                     #:note (lambda () "a note")
                                     #:empty "Nothing here"
                                     #:refresh-on '(test-panel-rows-changed)
                                     #:on-select (lambda (r) (set! selected-log (cons (row-key r) selected-log))))
                   #:actions (list (panel-action "Open" (lambda (r) (set! ran (cons (row-key r) ran))) #:default? #t)
                                   (panel-action "Always" void #:when (lambda (r) #t)))))
(define fr (new frame% [label "panel test"] [width 320] [height 500]))   ; never shown
(define pv (new panel-view% [parent fr] [panel p]))
(define lst (send pv get-list))

(test-case "the rows are a list projection"
  (check-true (is-a? lst list-projection<%>))
  (check-true (is-a? lst text-projection<%>))
  (check-equal? (send lst projection-title) "Things")
  (check-equal? (send lst projection-text) "Alpha\t1\nBeta\t2\n  Beta one\t3")
  (check-equal? (send lst row-count) 3)
  (check-equal? (send lst row-cells-at 2) '("Beta one" "3"))
  (check-equal? (send lst row-depth-at 2) 1 "a child is drawn indented under its parent"))

(test-case "columns: the first takes the width the narrow later ones leave"
  (local-require (only-in "../rally/host/gui/list.rkt" column-layout))
  (define cols (column-layout 500 2 '(110) #t))
  (define w0 (cadr (car cols))) (define w1 (cadr (cadr cols)))
  (check-true (> w0 (* 2 w1)) "the row's text is the wide column")
  (check-true (<= (+ w0 w1) 500)))

(test-case "nothing selected: no detail, the row action off, a row-less action on, the note shown"
  (send pv select-key! #f)
  (check-false (send pv selected-row))
  (check-false (send lst projection-selected-text))
  (check-equal? (send pv detail-text) "")
  (check-equal? (send pv note-text) "a note")
  (check-false (send pv action-enabled? "Open"))
  (check-true (send pv action-enabled? "Always")))

(test-case "selecting by key follows something else: the description is not told"
  (set! selected-log '())
  (send pv select-key! 'b)
  (check-equal? (row-key (send pv selected-row)) 'b)
  (check-equal? (send pv detail-text) "detail B")
  (check-true (send pv action-enabled? "Open"))
  (check-equal? selected-log '()))

(test-case "Find selects the next matching row, wraps, and goes backward"
  (set! selected-log '())
  (send pv select-key! 'a)
  (check-true (send lst projection-find! "beta one"))
  (check-equal? (row-key (send pv selected-row)) 'b1)
  (check-equal? selected-log '(b1) "a row the person found is a row the person selected")
  (check-true (send lst projection-find! "alpha"))          ; wraps past the end
  (check-equal? (row-key (send pv selected-row)) 'a)
  (check-true (send lst projection-find! "BETA" 'backward)) ; case-insensitive, backward, wraps
  (check-equal? (row-key (send pv selected-row)) 'b1)
  (check-false (send lst projection-find! "zebra"))
  (check-equal? (row-key (send pv selected-row)) 'b1 "a failed Find leaves the selection alone")
  (check-false (send lst projection-find! "")))

(test-case "Select All selects every row"
  (send lst projection-select-all!)
  (check-equal? (send lst projection-selected-text) (send lst projection-text)))

(test-case "a refresh asks again and keeps the selection on the same key"
  (send pv select-key! 'b)
  (set! rows-now (list (row 'c '("Gamma" "4") 'C) (row 'b '("Beta" "2") 'B)))
  (run-hook 'test-panel-rows-changed)
  (check-equal? (send lst row-count) 2)
  (check-equal? (row-key (send pv selected-row)) 'b)
  (check-equal? (car (send lst row-cells-at 0)) "Gamma"))

(test-case "the empty state is a label, never a row"
  (set! rows-now '())
  (send pv refresh!)
  (check-equal? (send lst row-count) 0)
  (check-equal? (send lst get-number) 0)
  (check-equal? (send lst get-empty) "Nothing here")
  (send lst set-selection 0)
  (check-false (send pv selected-row))
  (check-equal? (send lst projection-text) ""))

(test-case "actions run on the selected row; Return runs the default"
  (set! rows-now (list (row 'a '("Alpha" "1") 'A)))
  (send pv refresh!)
  (send pv select-key! 'a)
  (set! ran '())
  (send pv run-action-named! "Open")
  (check-equal? ran '(a))
  (send pv on-subwindow-char lst (new key-event% [key-code #\return]))
  (check-equal? ran '(a a))
  (check-exn exn:fail:contract? (lambda () (send pv run-action-named! "No such action"))))

(test-case "dispose! removes the view's hooks"
  (send pv dispose!)
  (set! rows-now (list (row 'x '("X" "9") 'X) (row 'y '("Y" "9") 'Y)))
  (run-hook 'test-panel-rows-changed)
  (check-equal? (send lst row-count) 1 "a disposed view no longer refreshes"))

(test-case "a view's filters: a choice above the rows, the first one chosen to begin with"
  (define fp (register-panel! 'test-filters #:title "Filtered"
                              #:view (table-view #:columns '("Name")
                                                 #:rows (lambda () (list (row 1 '("one") 'odd) (row 2 '("two") 'even)
                                                                         (row 3 '("three") 'odd)))
                                                 #:filters (list (cons "All" (lambda (r) #t))
                                                                 (cons "Odd" (lambda (r) (eq? (row-data r) 'odd)))))))
  (define fv (new panel-view% [parent fr] [panel fp]))
  (check-equal? (send fv filter-label) "All")
  (check-equal? (send (send fv get-list) row-count) 3)
  (send fv choose-filter! 1)
  (check-equal? (send fv filter-label) "Odd")
  (check-equal? (send (send fv get-list) projection-text) "one\nthree")
  (check-false (send pv filter-label) "a view without filters has no choice")
  (check-exn exn:fail:contract? (lambda () (list-view #:rows (lambda () '()) #:filters '(("x" . 1)))))
  (send fv dispose!)
  (unregister-panel! 'test-filters))

;; ---- forms, the dialog place, document views ---------------------------------------------------

(require racket/file "../rackmac/patch.rkt" "../rackmac/panels.rkt" "../rackmac/ui/panels-gui.rkt" "../rackmac/editor.rkt")

(test-case "a form in a dialog: check box, choice, text and number fields read and change their values"
  (define state (make-hasheq '((wrap . #t) (paper . a4) (name . "Pat") (width . 72))))
  (define (fld key label kind #:choices [choices '()])
    (panel-field key label #:kind kind #:choices choices
                 #:get (lambda () (hash-ref state key)) #:set! (lambda (v) (hash-set! state key v))))
  (register-panel! 'test-form #:title "Export Options" #:place 'dialog
                   #:view (form-view #:fields (list (fld 'wrap "Wrap lines" 'check)
                                                    (fld 'paper "Paper" 'choice #:choices '((letter . "US Letter") (a4 . "A4")))
                                                    (fld 'name "Author" 'text)
                                                    (fld 'width "Width" 'number))))
  (define-values (dlg fv) (make-panel-dialog 'test-form))
  (check-equal? (send dlg get-label) "Export Options")
  (check-false (send fv get-list) "a form has no rows")
  (define cb (send fv control-for 'wrap))
  (send cb set-value #f)
  (send cb command (new control-event% [event-type 'check-box]))
  (check-false (hash-ref state 'wrap))
  (define ch (send fv control-for 'paper))
  (check-equal? (send ch get-string-selection) "A4")
  (send ch set-selection 0)
  (send ch command (new control-event% [event-type 'choice]))
  (check-equal? (hash-ref state 'paper) 'letter)
  (define name (send fv control-for 'name))
  (send name set-value "Pat Lee")
  (send name command (new control-event% [event-type 'text-field-enter]))
  (check-equal? (hash-ref state 'name) "Pat Lee")
  (define width (send fv control-for 'width))
  (send width set-value "wide")
  (send width command (new control-event% [event-type 'text-field-enter]))
  (check-equal? (hash-ref state 'width) 72 "not a number: not applied, and the field snaps back")
  (check-equal? (send width get-value) "72")
  (send width set-value "66")
  (send width command (new control-event% [event-type 'text-field-enter]))
  (check-equal? (hash-ref state 'width) 66)
  (check-exn exn:fail:contract? (lambda () (make-panel-dialog 'test-view)) "a 'right panel is not a dialog")
  (send fv dispose!)
  (unregister-panel! 'test-form))

;; A toy grammar for a document view: "- [ ] task" lines are rows; Mark Done patches "[ ]" to "[x]".
(define (task-rows text)
  (for/list ([m (in-list (regexp-match-positions* #rx"(?m:^- \\[([ x])\\] ([^\n]*))" text #:match-select values))])
    (define label (substring text (car (caddr m)) (cdr (caddr m))))
    (row label (list label (if (string=? (substring text (car (cadr m)) (cdr (cadr m))) "x") "Done" "Open"))
         (car (cadr m)))))      ; data: where the box's mark is

(test-case "a document view: rows parsed from a file; an action's edits patch the file, or its open tab"
  (define dir (make-temporary-file "rackmac-docview~a" 'directory))
  (define file (build-path dir "tasks.md"))
  (display-to-file "# Tasks\n\n- [ ] Draft the memo\n- [x] File the motion\n\nNotes stay as they are.\n" file)
  (register-panel! 'test-tasks #:title "Tasks"
                   #:view (document-view #:path (lambda () file) #:parse task-rows #:columns '("Task" "State"))
                   #:actions (list (panel-action "Mark Done" (lambda (r) (list (edit (row-data r) (add1 (row-data r)) "x"))))))
  (define tv (new panel-view% [parent fr] [panel (find-panel 'test-tasks)]))
  (check-equal? (send (send tv get-list) projection-text) "Draft the memo\tOpen\nFile the motion\tDone")
  (send tv select-key! "Draft the memo")
  (send tv run-action-named! "Mark Done")
  (check-equal? (file->string file) "# Tasks\n\n- [x] Draft the memo\n- [x] File the motion\n\nNotes stay as they are.\n")
  (check-equal? (cadr (row-cells (send tv selected-row))) "Done" "the rows are read again")
  (define stamp (file->string file))
  (send tv run-action-named! "Mark Done")
  (check-equal? (file->string file) stamp "an edit that changes nothing writes nothing")
  ;; open in a tab with an unsaved edit: the tab is patched, the file waits
  (display-to-file "- [ ] One\n" file #:exists 'truncate)
  (define b (open-file! file))
  (replace-range! (buffer-length b) (buffer-length b) "- [ ] Two\n" b)
  (send tv refresh!)
  (send tv select-key! "Two")
  (send tv run-action-named! "Mark Done")
  (check-equal? (buffer-text b) "- [ ] One\n- [x] Two\n")
  (check-equal? (file->string file) "- [ ] One\n")
  (kill-buffer! b)
  (send tv dispose!)
  (unregister-panel! 'test-tasks))

(test-case "filters may be a thunk, asked again on each refresh; the chosen label is kept while offered"
  (define names '("Ann"))
  (define dp
    (register-panel! 'test-dynamic-filters
                     #:title "People"
                     #:view (list-view #:rows (lambda () (for/list ([n '("Ann" "Bob" "Cy")]) (row n (list n) n)))
                                       #:filters (lambda () (cons (cons "All" (lambda (r) #t))
                                                                  (for/list ([n names]) (cons n (lambda (r) (equal? (row-data r) n)))))))))
  (define dv (new panel-view% [parent fr] [panel dp]))
  (check-equal? (send dv filter-labels) '("All" "Ann"))
  (set! names '("Ann" "Bob"))
  (send dv refresh!)
  (check-equal? (send dv filter-labels) '("All" "Ann" "Bob"))
  (send dv choose-filter! 2)
  (check-equal? (map row-key (send (send dv get-list) rows)) '("Bob"))
  (set! names '("Ann"))
  (send dv refresh!)
  (check-equal? (send dv filter-label) "All" "Bob's filter went away: back to the first")
  (check-equal? (length (send (send dv get-list) rows)) 3)
  (check-exn exn:fail:contract? (lambda () (list-view #:rows (lambda () '()) #:filters 'nope)))
  (send dv dispose!)
  (unregister-panel! 'test-dynamic-filters))

(test-case "the detail box follows the theme when it changes, not only when it was made"
  (local-require (only-in "../rackmac/ui/tokens.rkt" set-appearance! token-hex current-appearance))
  (define before current-appearance)
  (define v (new panel-view% [parent fr] [panel p]))      ; pv was disposed above
  (for ([app '(dark light dark)])
    (set-appearance! app)
    (run-hook 'theme-changed)
    (define-values (bg fg) (send v detail-colors))
    (check-equal? (list bg fg) (list (token-hex 'surface app) (token-hex 'text app)) (format "~a" app)))
  (send v dispose!)
  (set-appearance! before)
  (run-hook 'theme-changed))
