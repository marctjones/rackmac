#lang racket/base
;; The grid (rackmac/table-view.rkt, tab-grid and tab-surface): a .csv opened through open-file! in the real,
;; hidden main window shows a native NSTableView whose cells are the table's; the Table menu is on the bar
;; (and Format is not); the grid's keys move, extend, edit and clear through the document; Save writes the
;; file; closing the tab frees the native views. Nothing is judged by looking: text, geometry and editability
;; are read from the views, releases from a counting -dealloc. Nothing here needs a focused window or a
;; keystroke: keys are handed to the view's own handler, which is what its keyDown: calls.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/string racket/file
         "../rackmac/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt"
         "../rackmac/mode.rkt" "../rackmac/document-view.rkt" "../rackmac/table-document.rkt"
         "../rackmac/table-view.rkt" "../rackmac/lang-table.rkt" "../rackmac/status-defaults.rkt"
         "../rackmac/status.rkt" "../rackmac/keymap.rkt" "../rackmac/table/model.rkt"
         (only-in "../rackmac/document-kind.rkt" active-kind table-document?))

(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "table-grid-~a" 'directory))
(define (write-file! name content)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (if (bytes? content) (write-bytes content o) (write-string content o))) #:exists 'truncate)
  p)
(define csv "Name,Status,Amount\r\nAcme,Open,10\r\n\"Beta, Inc\",Closed,9\r\nCarol,Open,100\r\n")
(define (open! p) (let ([b (open-file! p)]) (set-current-buffer! b) (pump) b))
(define (key! v code #:chars [chars #f] #:shift [shift #f] #:cmd [cmd #f] #:alt [alt #f])
  (send v handle-key! code (or chars (and (char? code) (string code))) shift cmd #f alt))

(test-case "a .csv opens as a table: the Language, the document, the tab's derived text"
  (define p (write-file! "matters.csv" csv))
  (define b (open! p))
  (check-eq? (send b get-mode) 'table-mode)
  (define d (current-document))
  (check-true (is-a? d table-document%))
  (check-eq? (table-document-of b) d)
  (check-eq? (active-kind) 'table)
  (check-false (send b read-only-reason))
  (check-equal? (send b get-text) (send d document-text) "the tab's text is the projection, derived")
  (check-false (send b is-modified?))
  (check-equal? (send b local-ref 'eol #f) "\r\n" "the status bar's line ending is the file's")
  (kill-buffer! b))

(test-case "the window shows the native grid with the table's cells, columns A B C and a gutter"
  (define b (open! (write-file! "grid.csv" csv)))
  (define d (current-document))
  (define v (main-document-view))
  (check-true (is-a? v table-view%))
  (check-equal? (send (main-tabs) get-children) (list v))
  (check-equal? (send v native-row-count) 4)
  (check-equal? (send v native-column-count) 4 "a gutter and three columns")
  (check-equal? (send v native-column-titles) '("" "A" "B" "C"))
  (check-equal? (send v native-cell-text 0 -1) "1" "the gutter numbers rows from 1")
  (check-equal? (send v native-cell-text 2 -1) "3")
  (check-equal? (for/list ([r 4]) (for/list ([c 3]) (send v native-cell-text r c)))
                (list '("Name" "Status" "Amount") '("Acme" "Open" "10") '("Beta, Inc" "Closed" "9") '("Carol" "Open" "100"))
                "a quoted comma is one cell")
  (check-false (send v native-cell-editable? 1 1) "cells are editable only while being edited")
  ;; cells are laid out left to right and top to bottom, and hit-testing agrees
  (define r00 (send v native-cell-rect 1 0))
  (define r01 (send v native-cell-rect 1 1))
  (check-true (> (car r01) (car r00)))
  (check-equal? (send v native-cell-at-point (+ (car r01) 3.0) (+ (cadr r01) 3.0)) (cons 1 1))
  (check-equal? (send v native-cell-at-point 10.0 (+ (cadr r00) 3.0)) (cons 1 -1) "the gutter is column -1")
  (kill-buffer! b))

(test-case "the Table menu is on the bar for a table, Format is not, and neither stays for other documents"
  (define b (open! (write-file! "menus.csv" csv)))
  (pump)
  (check-not-false (menu-for-title "Table"))
  (check-false (menu-for-title "Format") "a table has no Format menu")
  (define table-menu (menu-for-title "Table"))
  (check-equal? (map (lambda (i) (send i get-label)) (filter (lambda (i) (is-a? i selectable-menu-item<%>)) (send table-menu get-items)))
                '("Insert Row Above" "Insert Row Below" "Delete Rows" "Move Rows Up" "Move Rows Down"
                  "Insert Column Left" "Insert Column Right" "Delete Columns" "Move Column Left" "Move Column Right"
                  "Sort A to Z" "Sort Z to A" "First Row Is Header" "Clear Contents"))
  (check-true (command-enabled? (find-command 'grid-insert-row-above)))
  (check-true (command-checked? (find-command 'grid-first-row-is-header)))
  (define plain (open! (write-file! "plain.txt" "just text\n")))
  (pump)
  (check-false (menu-for-title "Table") "no Table menu for a text file")
  (check-false (command-enabled? (find-command 'grid-insert-row-above)))
  (kill-buffer! plain)
  (kill-buffer! b))

(test-case "every Table command has a title, aliases and one plain sentence of help, and no Emacs vocabulary"
  (define names '(grid-insert-row-above grid-insert-row-below grid-delete-rows grid-move-rows-up grid-move-rows-down
                  grid-insert-column-left grid-insert-column-right grid-delete-columns grid-move-column-left
                  grid-move-column-right grid-sort-ascending grid-sort-descending grid-first-row-is-header
                  grid-clear-contents))
  (for ([n names])
    (define c (find-command n))
    (check-not-false c (format "~a exists" n))
    (check-equal? (command-menu c) "Table")
    (check-true (pair? (command-aliases c)) (format "~a has aliases" n))
    (check-regexp-match #rx"[.]$" (command-help c))
    (check-false (regexp-match? #rx"(?i:buffer|kill|yank|emacs|meta-)" (string-append (command-title c) (command-help c) (string-join (command-aliases c))))
                 (format "~a: no Emacs words" n)))
  (check-equal? (length (keymap-bindings table-keymap)) 2 "Alt-Up and Alt-Down move rows"))

(test-case "the grid's keys move, extend, jump, clear and are selection in the document"
  (define b (open! (write-file! "keys.csv" csv)))
  (define d (current-document))
  (define v (main-document-view))
  (define (active) (call-with-values (lambda () (send d active-cell)) list))
  (define (range) (call-with-values (lambda () (send d selection-range)) list))
  (check-equal? (active) '(0 0))
  (check-true (key! v 'down)) (check-true (key! v 'right))
  (check-equal? (active) '(1 1))
  (key! v 'down #:shift #t) (key! v 'right #:shift #t)
  (check-equal? (range) '(1 1 2 2))
  (check-equal? (active) '(2 2) "shift extends from the anchor")
  (key! v 'left)
  (check-equal? (range) '(2 1 2 1) "an arrow without shift collapses to a cell")
  (key! v 'down #:cmd #t)
  (check-equal? (active) '(3 1) "⌘↓ goes to the last row")
  (key! v 'right #:cmd #t)
  (check-equal? (active) '(3 2))
  (key! v 'left #:cmd #t)
  (check-equal? (active) '(3 0))
  (key! v 'up #:cmd #t #:shift #t)
  (check-equal? (range) '(0 0 3 0) "⇧⌘↑ extends to the top")
  (key! v #\tab)
  (check-equal? (active) '(0 1) "Tab moves right")
  (key! v #\tab #:shift #t)
  (check-equal? (active) '(0 0))
  (key! v 'up) (key! v 'left)
  (check-equal? (active) '(0 0) "the edges stop the cursor")
  ;; a command key that is not the grid's is left for the keymaps
  (check-false (key! v #\c #:cmd #t))
  (check-false (key! v 'f1))
  ;; Delete clears the selection, one undo step
  (key! v 'down) (key! v 'down #:shift #t)
  (key! v 'delete)
  (check-equal? (send d cell-text 1 0) "")
  (check-equal? (send d cell-text 2 0) "")
  (check-equal? (send v native-cell-text 1 0) "" "the view repainted from the table")
  (send d undo)
  (check-equal? (send v native-cell-text 2 0) "Beta, Inc")
  (kill-buffer! b))

(test-case "typing starts an edit that replaces the cell; Return commits as one undo step and moves down"
  (define p (write-file! "edit.csv" csv))
  (define b (open! p))
  (define d (current-document))
  (define v (main-document-view))
  (send d select-cell! 1 1)
  (check-true (key! v #\W #:chars "W"))
  (check-true (send v editing?) "a printable key opens the editor")
  (check-equal? (send v editing-cell) '(1 . 1))
  (check-true (send v native-cell-editable? 1 1) "the field is editable while it is edited")
  (check-equal? (send d cell-text 1 1) "Open" "nothing reaches the document until the edit ends")
  (send v edit-ended! "Withheld" 16)             ; what the field's delegate calls on Return
  (pump)
  (check-false (send v editing?))
  (check-equal? (send d cell-text 1 1) "Withheld")
  (check-equal? (call-with-values (lambda () (send d active-cell)) list) '(2 1) "Return moves down")
  (check-equal? (send v native-cell-text 1 1) "Withheld")
  (check-false (send v native-cell-editable? 1 1) "editable again only on demand")
  (send d undo)
  (check-equal? (send d cell-text 1 1) "Open")
  ;; Escape (movement 23) leaves the cell as it was
  (send d select-cell! 1 1)
  (key! v #\return)
  (check-true (send v editing?) "Return edits the cell, keeping its text")
  (send v edit-ended! "ignored" 23)
  (pump)
  (check-equal? (send d cell-text 1 1) "Open")
  ;; Tab commits and moves right
  (key! v #\return)
  (send v edit-ended! "Pending" 17)
  (pump)
  (check-equal? (list (send d cell-text 1 1) (call-with-values (lambda () (send d active-cell)) list)) '("Pending" (1 2)))
  ;; a read-only document does not edit
  (send d undo)
  (kill-buffer! b))

(test-case "Save writes the file's own bytes with only the edited row changed; the tab is clean afterwards"
  (define p (write-file! "save.csv" csv))
  (define b (open! p))
  (define d (current-document))
  (check-false (command-enabled? (find-command 'undo)) "nothing to undo yet")
  (send d set-cell-text! 3 0 "Caroline")
  (check-true (send b is-modified?))
  (check-true (command-enabled? (find-command 'undo)))
  (send b save-to! (send b get-path))
  (check-equal? (file->string p) "Name,Status,Amount\r\nAcme,Open,10\r\n\"Beta, Inc\",Closed,9\r\nCaroline,Open,100\r\n")
  (check-false (send b is-modified?))
  (check-false (send d is-modified?))
  (check-equal? (send b get-text) (send d document-text) "the tab's derived text follows the save")
  (kill-buffer! b)
  ;; a file with an unclosed quote is text, editable, with its reason
  (define q (write-file! "bad.csv" "a,b\n1,\"oops\n3,4\n"))
  (define qb (open! q))
  (check-false (table-document-of qb))
  (check-false (send qb read-only-reason))
  (check-regexp-match #rx"line 2 never closes" (send qb local-ref 'file-note ""))
  (check-equal? (send qb get-text) "a,b\n1,\"oops\n3,4\n")
  (kill-buffer! qb)
  ;; an Excel workbook named .csv is read-only, with its sentence
  (define x (write-file! "book.csv" #"PK\3\4\0\0xl/workbook.xml"))
  (define xb (open! x))
  (check-regexp-match #rx"Excel workbook named .csv" (send xb read-only-reason))
  (kill-buffer! xb))

(test-case "Table commands run through the menu's commands and are one undo step each"
  (define b (open! (write-file! "cmds.csv" csv)))
  (define d (current-document))
  (send d select-cell! 1 0)
  (run-command 'grid-insert-row-below)
  (check-equal? (send d nrows) 5)
  (run-command 'grid-delete-rows)
  (check-equal? (send d nrows) 4)
  (send d select-cell! 1 0)
  (run-command 'grid-insert-column-right)
  (check-equal? (send d ncols) 4)
  (check-equal? (send (main-document-view) native-column-count) 5 "the grid grew a column")
  (run-command 'undo)
  (check-equal? (send (main-document-view) native-column-count) 4)
  (send d select-cell! 1 2)
  (run-command 'grid-sort-descending)
  (check-equal? (send d cell-text 1 0) "Carol")
  (run-command 'grid-first-row-is-header)
  (check-false (send d header-row-on?))
  (check-false (command-checked? (find-command 'grid-first-row-is-header)))
  (run-command 'select-all)
  (check-equal? (send d selection-count) 12)
  (define seg (for/first ([s (in-list (status-segments))] #:when (eq? (status-segment-name s) 'table-size)) s))
  (check-equal? ((status-segment-thunk seg)) "12 cells selected")
  (send d select-cell! 0 0)
  (check-equal? ((status-segment-thunk seg)) "4 rows · 3 columns")
  (kill-buffer! b))

(test-case "closing the tab frees the native views"
  (define before (grid-views-freed))
  (define b (open! (write-file! "free.csv" csv)))
  (define v (main-document-view))
  (check-true (is-a? v table-view%))
  (kill-buffer! b)
  (pump 20)
  (collect-garbage)
  (check-true (> (grid-views-freed) before) "the NSTableView was deallocated"))

(delete-directory/files dir)
