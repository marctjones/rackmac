#lang racket/base
;; The table grid on Rally (rackmac/ext/tables/table-grid.rkt; rackmac #474, #476): a .csv opened in the app on
;; Rally (rally-app.rkt, on Rally's headless host) shows Rally's data grid over the table document. The grid's
;; keys move and extend the document's selection; typing, Return, Tab and Mod-Return edit through the document,
;; one undo step each; keys the grid does not use reach the tab's keymaps (undo, copy); the Table menu is on
;; the bar for a table; Save writes the file's own bytes. Replaces the NSTableView grid's test.
(require "headless-host.rkt")   ; first: Rally's host is the headless one, chosen when it loads
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string 
         (only-in "../rackmac/rally-app.rkt" open-rally-app rally-app-menu-bar rally-app-dump)
         (only-in "../rackmac/editor.rkt" current-buffer)
         (only-in "../rackmac/document-view.rkt" buffer-document)
         (only-in "../rackmac/command.rkt" run-command find-command command-checked?)
         (only-in "../rackmac/host.rkt" clipboard-text)
         (only-in "../rally/host/window.rkt" window-root window-run-frame! run-host-step!)
         (only-in "../rally/root.rkt" root-key! root-focused)
         (only-in "../rally/input.rkt" shortcut-mod)
         (only-in "../rally/menu-bar.rkt" menu-bar*-menus bar-menu*-label)
         (only-in "../rally/element.rkt" property)
         "../rally/grid-source.rkt" "../rally/elements/grid-view.rkt")

(define dir (make-temporary-file "table-grid~a" 'directory))
(define csv "Name,Status,Amount\r\nAcme,Open,10\r\n\"Beta, Inc\",Closed,9\r\nCarol,Open,100\r\n")
(define file (build-path dir "matters.csv"))
(call-with-output-file file (lambda (o) (void (write-string csv o))))

(define win (open-rally-app file))
(define (step!) (run-host-step! #:timeout 0) (window-run-frame! win))
(define (key! k . mods) (root-key! (window-root win) 'key-down k #:mods mods) (step!))
(define M shortcut-mod)
(define d (buffer-document (current-buffer)))
(define gv (root-focused (window-root win)))
(define (active) (call-with-values (lambda () (send d active-cell)) list))
(define (range) (call-with-values (lambda () (send d selection-range)) list))
(define (property-of el) (property el 'source))
(step!)

(test-case "a .csv opens in Rally's data grid over the table document"
  ;; the extension's own instance of table-document.rkt made it: its class, not this test's copy
  (check-true (object-method-arity-includes? d 'set-range-text! 5))
  (check-true (grid-view? gv) "the grid has the keyboard")
  (define src (property-of gv))
  (check-equal? (list (grid-source-rows src) (grid-source-columns src)) '(4 3))
  (check-equal? (grid-source-cell src 2 0) "Beta, Inc" "cells are the document's, unquoted")
  (check-equal? (grid-source-cell-kind src 0 0) 'header "the first row is a header")
  (check-not-false (grid-view-cell-rect gv 3 2) "a small table is all in view")
  (check-true (string-contains? (rally-app-dump) "Beta, Inc")))

(test-case "the Table menu is on the bar for a table"
  (check-not-false (member "Table" (map bar-menu*-label (menu-bar*-menus (rally-app-menu-bar))))))

(test-case "the grid's keys are the document's selection"
  (key! 'down) (key! 'right)
  (check-equal? (active) '(1 1))
  (key! 'down 'shift) (key! 'right 'shift)
  (check-equal? (range) '(1 1 2 2))
  (check-equal? (active) '(1 1) "Shift-arrows keep the active cell")
  (key! 'up M)
  (check-equal? (active) '(0 1) "Mod-Up: the edge of the data")
  (key! 'tab)
  (check-equal? (active) '(0 2)))

(test-case "typing replaces a cell; Return commits as one undo step; Mod-Z reaches the keymap"
  (send d select-cell! 1 1)
  (step!)
  (key! #\W) (key! #\o) (key! #\n)
  (check-true (grid-view-editing? gv))
  (check-equal? (send d cell-text 1 1) "Open" "nothing reaches the document while editing")
  (key! 'enter)
  (check-equal? (send d cell-text 1 1) "Won")
  (check-equal? (active) '(2 1) "Return moves down")
  (check-true (send (current-buffer) is-modified?))
  (key! #\z M)
  (check-equal? (send d cell-text 1 1) "Open" "Mod-Z is the document's undo, through the tab's keymaps")
  (check-equal? (grid-source-cell (property-of gv) 1 1) "Open" "and the grid shows it"))

(test-case "Mod-Return fills the selection, Delete clears it, each one undo step"
  (send d set-selection! 1 2 2 2)
  (step!)
  (key! #\0) (key! 'enter M)
  (check-equal? (list (send d cell-text 1 2) (send d cell-text 2 2)) '("0" "0"))
  (send d undo)
  (check-equal? (list (send d cell-text 1 2) (send d cell-text 2 2)) '("10" "9"))
  (key! 'delete)
  (check-equal? (list (send d cell-text 1 2) (send d cell-text 2 2)) '("" ""))
  (send d undo)
  (check-equal? (send d cell-text 2 2) "9"))

(test-case "Mod-C copies the selection as a spreadsheet does, through the keymap"
  (send d set-selection! 1 0 2 1)
  (step!)
  (key! #\c M)
  (check-equal? (clipboard-text) "Acme\tOpen\nBeta, Inc\tClosed" "tab-separated: no quotes a spreadsheet would not write"))

(test-case "Table commands change the grid; First Row Is Header unfreezes the first row"
  (send d select-cell! 1 0)
  (run-command 'grid-insert-row-below)
  (step!)
  (check-equal? (grid-source-rows (property-of gv)) 5)
  (run-command 'undo)
  (step!)
  (check-equal? (grid-source-rows (property-of gv)) 4)
  (check-equal? (grid-view-top gv) 1 "the header row is frozen")
  (run-command 'grid-first-row-is-header)
  (step!)
  (check-false (command-checked? (find-command 'grid-first-row-is-header)))
  (check-equal? (grid-source-cell-kind (property-of gv) 0 0) 'plain)
  (check-equal? (grid-view-top gv) 0)
  (run-command 'grid-first-row-is-header)
  (step!))

(test-case "Save writes the file's own bytes with only the edited row changed"
  (send d set-cell-text! 3 0 "Caroline")
  (send (current-buffer) save-to! (send (current-buffer) get-path))
  (check-equal? (file->string file) "Name,Status,Amount\r\nAcme,Open,10\r\n\"Beta, Inc\",Closed,9\r\nCaroline,Open,100\r\n")
  (check-false (send (current-buffer) is-modified?)))
