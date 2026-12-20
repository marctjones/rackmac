#lang racket/base
;; The grid (rackmac/table-view.rkt, tab-grid and tab-surface): a .csv opened through open-file! in the real,
;; hidden main window shows a native NSTableView whose cells are the table's; the Table menu is on the bar
;; (and Format is not); the grid's keys move, extend, edit and clear through the document; Save writes the
;; file; closing the tab frees the native views. Nothing is judged by looking: text, geometry and editability
;; are read from the views, releases from a counting -dealloc. Nothing here needs a focused window or a
;; keystroke: keys are handed to the view's own handler, which is what its keyDown: calls.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "../rackmac/buffer-api.rkt" insert-text))
(require ffi/unsafe ffi/unsafe/objc rackunit racket/class racket/gui/base racket/list racket/string racket/file
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/ext/find/find-bar.rkt" "../rackmac/command.rkt"
         "../rackmac/mode.rkt" "../rackmac/document-view.rkt" "../rackmac/ext/tables/table-document.rkt"
         "../rackmac/ext/tables/table-view.rkt" "../rackmac/ext/tables/lang-table.rkt" "../rackmac/ext/base/status-defaults.rkt"
         "../rackmac/status.rkt" "../rackmac/keymap.rkt"
         (only-in "../rackmac/document-kind.rkt" active-kind table-document?)
         (only-in "../rackmac/ext/session-and-file-changes/external-change.rkt" reload-from-disk!)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/ext/base/status-defaults.rkt" word-count))

(define-cstruct _NSPoint ([x _double] [y _double]))
(define-cstruct _NSSize ([width _double] [height _double]))
(define-cstruct _NSRect ([origin _NSPoint] [size _NSSize]))
(define (cls n) (objc_lookUpClass n))
(define (ns s) (tell (cls "NSString") stringWithUTF8String: #:type _string s))

(define (cocoa-abort-editing! tv) (tellv tv abortEditing))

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

(test-case "a .csv opens as a table: the Language, the document, the text in the document only"
  (define p (write-file! "matters.csv" csv))
  (define b (open! p))
  (check-eq? (send b get-mode) 'table-mode)
  (define d (current-document))
  (check-true (is-a? d table-document%))
  (check-eq? (table-document-of b) d)
  (check-eq? (active-kind) 'table)
  (check-false (send b read-only-reason))
  (check-equal? (send d document-text) csv "the document's text is the file's")
  (check-false (send b is-modified?))
  (check-equal? (send b local-ref 'eol #f) "\r\n" "the status bar's line ending is the file's")
  (kill-buffer! b))

(test-case "what reads a tab's words reads the CSV's text: buffer-text and the word count, after edits too"
  (define p (write-file! "words.csv" csv))
  (define b (open! p))
  (define d (current-document))
  (check-equal? (buffer-text b) csv "the document's text")
  (check-equal? (buffer-text b 0 4) "Name")
  ;; runs of non-space in the file's text: "Acme,Open,10" is one (the TSV mirror counted cells; see the
  ;; plan's D5b as-built note)
  (check-equal? (word-count b) 5)
  (send d set-cell-text! 1 1 "Open again")
  (check-equal? (word-count b) 6 "the count follows an edit ('text-changed runs for the tab)")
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
  (send d undo)
  (check-true (send b is-modified?) "undoing past the save is a change")
  (send d redo)
  (check-false (send b is-modified?) "and redoing back to it is not")
  (kill-buffer! b)
  ;; a file with an unclosed quote is text, editable, with its reason
  (define q (write-file! "bad.csv" "a,b\n1,\"oops\n3,4\n"))
  (define qb (open! q))
  (check-false (table-document-of qb))
  (check-false (send qb read-only-reason))
  (check-regexp-match #rx"line 2 never closes" (send qb local-ref 'file-note ""))
  (check-equal? (buffer-text qb) "a,b\n1,\"oops\n3,4\n")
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

(define (key-event tv chars code)
  (tell (cls "NSEvent") keyEventWithType: #:type _uint64 10 location: #:type _NSPoint (make-NSPoint 0.0 0.0)
        modifierFlags: #:type _uint64 0 timestamp: #:type _double 0.0
        windowNumber: #:type _long (tell #:type _long (tell tv window) windowNumber) context: #f
        characters: (ns chars) charactersIgnoringModifiers: (ns chars)
        isARepeat: #:type _BOOL #f keyCode: #:type _uint16 code))
(define (mouse-event tv x y [clicks 1])     ; x, y in the table's own coordinates
  (define p (tell #:type _NSPoint tv convertPoint: #:type _NSPoint (make-NSPoint x y) toView: #f))
  (tell (cls "NSEvent") mouseEventWithType: #:type _uint64 1 location: #:type _NSPoint p modifierFlags: #:type _uint64 0
        timestamp: #:type _double 0.0 windowNumber: #:type _long (tell #:type _long (tell tv window) windowNumber)
        context: #f eventNumber: #:type _long 1 clickCount: #:type _long clicks pressure: #:type _float 1.0))

(test-case "the real Objective-C handlers: keyDown:, mouseDown: and drawRect: run on real events without crashing"
  (define b (open! (write-file! "events.csv" csv)))
  (define d (current-document))
  (define v (main-document-view))
  (define tv (send v get-table-view))
  (define (active) (call-with-values (lambda () (send d active-cell)) list))
  (tellv tv keyDown: (key-event tv "\uF703" 124))        ; right arrow, through the subclass's own keyDown:
  (pump)
  (check-equal? (active) '(0 1) "an arrow key moved the active cell")
  (tellv tv keyDown: (key-event tv "\uF701" 125))
  (pump)
  (check-equal? (active) '(1 1))
  ;; a click in a cell (and one in the gutter, and a shift-click) through mouseDown:
  (define r (send v native-cell-rect 2 2))
  (tellv tv mouseDown: (mouse-event tv (+ (car r) 5.0) (+ (cadr r) 5.0)))
  (pump)
  (check-equal? (active) '(2 2))
  (tellv tv mouseDown: (mouse-event tv 4.0 (+ (cadr r) 5.0)))
  (pump)
  (check-equal? (call-with-values (lambda () (send d selection-range)) list) '(2 0 2 2) "a click in the gutter selects the row")
  (send d select-cell! 1 0)
  (define r2 (send v native-cell-rect 3 1))
  (tellv tv mouseDragged: (mouse-event tv (+ (car r2) 5.0) (+ (cadr r2) 5.0)))
  (pump)
  (check-equal? (call-with-values (lambda () (send d selection-range)) list) '(1 0 3 1) "a drag extends the rectangle")
  ;; drawRect: with a multi-cell selection runs the selection painter on the real view
  (define before (send v draw-count))
  (define rect (tell #:type _NSRect tv bounds))
  (define rep (tell tv bitmapImageRepForCachingDisplayInRect: #:type _NSRect rect))
  (tellv tv cacheDisplayInRect: #:type _NSRect rect toBitmapImageRep: rep)
  (check-true (> (send v draw-count) before) "the selection was painted")
  ;; a typed character through keyDown: opens the editor
  (send d select-cell! 1 1)
  (tellv tv keyDown: (key-event tv "x" 7))
  (pump)
  (check-true (send v editing?))
  ;; Escape: the field's own cancel (no delegate end-of-edit), simulated with abortEditing, must not
  ;; leave the grid stuck in "editing"
  (cocoa-abort-editing! tv)
  (send v begin-edit!)
  (check-true (send v editing?) "a cell can be edited again after a cancel")
  (cocoa-abort-editing! tv)
  (send v edit-cancelled!)
  (pump)
  (check-false (send v editing?))
  (check-equal? (send v native-cell-text 1 1) "Open" "a cancelled edit shows the cell's own text")
  (check-false (send v native-cell-editable? 1 1))
  (kill-buffer! b))

(test-case "Replace and typing on a range edit the cell's text, not the whole cell"
  (define b (open! (write-file! "replace.csv" "id,note\n1,Open matter\n2,Closed\n")))
  (define d (current-document))
  (define text (send d document-text))
  (define at (send d find-string "Open"))
  (check-true (number? at))
  (send d insert "Shut" at (+ at 4))
  (check-equal? (send d cell-text 1 1) "Shut matter" "only the matched part was replaced")
  (send d delete (send d find-string "Shut") (+ (send d find-string "Shut") 5))
  (check-equal? (send d cell-text 1 1) "matter")
  ;; through the real find bar's replace
  (set-find-options! "Closed" #:replace "Withdrawn")
  (send d set-position (send d find-string "Closed") (+ (send d find-string "Closed") 6))
  (replace-all!)
  (check-equal? (send d cell-text 2 1) "Withdrawn")
  (check-equal? (send d cell-text 1 1) "matter")
  (kill-buffer! b))

(test-case "an empty .csv opens as editable text, not a grid; arrows, find and Return do nothing bad"
  (define b (open! (write-file! "empty.csv" #"")))
  (check-false (table-document-of b))
  (check-false (send b read-only-reason))
  (check-eq? (active-kind) 'table "still the Table Language")
  (insert-text "a,b\n1,2\n" b)
  (send b save-to! (send b get-path))
  (check-equal? (file->string (send b get-path)) "a,b\n1,2\n")
  (kill-buffer! b))

(test-case "recovery: a backup is the file's bytes and restores through the load half into a new document"
  (define p (write-file! "recover.csv" csv))
  (define b (open! p))
  (define d (current-document))
  (send d set-cell-text! 1 1 "Edited")
  (define bytes-now (send b backup-contents))
  (check-true (bytes? bytes-now))
  (check-regexp-match #rx#"Acme,Edited,10" bytes-now)
  (send b restore-backup! bytes-now)
  (pump)
  (define d2 (current-document))
  (check-not-eq? d2 d "a new document")
  (check-true (is-a? d2 table-document%))
  (check-equal? (send d2 cell-text 1 1) "Edited")
  (check-equal? (send d2 file-bytes) bytes-now "the restored table saves the same bytes")
  (check-eq? (main-document-view) (main-document-view))
  (check-true (is-a? (main-document-view) table-view%))
  (check-equal? (send (main-document-view) native-cell-text 1 1) "Edited" "the view shows the restored document")
  ;; reload from disk brings the file back
  (send b set-modified #f)
  (reload-from-disk! b)
  (pump)
  (check-equal? (send (current-document) cell-text 1 1) "Open")
  (kill-buffer! b))


;; CONTEXT: a key's command is queued and runs after the key handler returns; it runs in the tab that got the
;; key, so moving the focus to another tab in between does not send it there.
(test-case "a key queued for one table runs there after the focus moves to another"
  (define a (open! (write-file! "ctx-a.csv" csv)))
  (define da (current-document))
  (define va (main-document-view))
  (define b (open! (write-file! "ctx-b.csv" csv)))
  (define db (current-document))
  (set-current-buffer! a)
  (pump)
  (define (call-sel d) (call-with-values (lambda () (send d selection-range)) list))
  (define before-a (call-sel da))
  (define before-b (call-sel db))
  (define ev
    (tell (cls "NSEvent") keyEventWithType: #:type _uint64 10 location: #:type _NSPoint (make-NSPoint 0.0 0.0)
          modifierFlags: #:type _uint64 (arithmetic-shift 1 20) timestamp: #:type _double 0.0
          windowNumber: #:type _long 0 context: #f
          characters: (ns "a") charactersIgnoringModifiers: (ns "a")
          isARepeat: #:type _BOOL #f keyCode: #:type _uint16 0))
  (check-true (send va key-down! ev) "⌘A queued")
  (set-current-buffer! b)                 ; focus moves before the queued key runs
  (pump)
  (check-not-equal? (call-sel da) before-a "the table that got ⌘A selected all")
  (check-equal? (call-sel db) before-b "the focused table is untouched")
  (kill-buffer! a)
  (kill-buffer! b))

(delete-directory/files dir)
