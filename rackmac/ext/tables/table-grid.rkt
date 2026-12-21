#lang racket/base
;; The grid of a table document on Rally (docs/TABULAR-MODE-DESIGN.md §4, §5.1-5.3; rackmac #474, #476):
;; Rally's data grid (rally/controls/data-grid.rkt) over a table-document%, in place of the macOS-only
;; NSTableView it replaces. It runs wherever Rally does (Cocoa, GTK, Win32, headless).
;;
;; The grid owns nothing: it reads the cells from the document (which reads them from the file's text and
;; its CSV structure, D5b), and everything it reports goes back to the document, which makes each change one
;; edit of that text and one undo step:
;;   - a selection (the grid's: an active cell and a far corner) -> set-selection!
;;   - an edit of one cell -> set-cell-text!; Mod-Return over a selection -> set-range-text!
;;   - Delete -> clear-selection!
;;   - a key the grid does not use (Mod-Z, Mod-C, Mod-S, the Table menu's Alt-Up ...) -> the tab's keymaps,
;;     as a text view's keys go (input.rkt's dispatch-key-event)
;; and the document tells the grid when the text changed (refresh!: an edit, an undo, an edit from another
;; view) or the selection moved (show-selection!: Find, a command).
;;
;; The first row, when the document's First Row Is Header is on, is a header: drawn in a medium weight and
;; frozen at the top while the rest scroll. The cell bar above the grid shows the active cell's whole text.
;;
;; Installs itself as table-document.rkt's table-view-maker when loaded (the tables extension's main.rkt).
(require racket/class racket/contract/base
         "table-document.rkt"
         (only-in "../../input.rkt" dispatch-key-event)
         (only-in "../../text-engine/view-rally.rkt" rally-key->key-like)
         (only-in "../../../rally/element.rkt" set-property! element-root element-owner)
         (only-in "../../../rally/root.rkt" root-focus!)
         "../../../rally/grid-source.rkt"
         "../../../rally/elements/grid-view.rkt"
         "../../../rally/controls/data-grid.rkt")
(provide table-grid%
         (contract-out [table-grid-source (-> (is-a?/c table-document%) grid-source?)]))

;; The document's cells as a grid source: what the grid reads, as the document has it now.
(define (table-grid-source doc)
  (grid-source #:rows (lambda () (send doc nrows))
               #:columns (lambda () (send doc ncols))
               #:cell (lambda (r c) (send doc cell-text r c))
               #:cell-kind (lambda (r c) (if (send doc header-row? r) 'header 'plain))
               #:editable? (lambda (r c) (not (send doc read-only-reason)))))

(define (root-of el) (let ([o (element-owner (element-root el))]) (and o (o 'root))))

(define table-grid%
  (class object%
    (init-field doc)
    (super-new)

    (define (doc-selection)
      (define-values (r c) (send doc selection-anchor))
      (define-values (er ec) (send doc selection-focus))
      (grid-selection r c er ec))
    (define (frozen) (if (and (send doc header-row-on?) (> (send doc nrows) 1)) 1 0))

    (define dg
      (data-grid #:source (table-grid-source doc)
                 #:selection (doc-selection)
                 #:frozen-rows (frozen)
                 #:name "Table"
                 #:on-select (lambda (s)
                               (send doc set-selection! (grid-selection-row s) (grid-selection-column s)
                                     (grid-selection-end-row s) (grid-selection-end-column s)))
                 #:on-edit (lambda (e)
                             (define g (cell-edit-range e))
                             (if (= 1 (grid-range-count g))
                                 (send doc set-cell-text! (grid-range-top g) (grid-range-left g) (cell-edit-text e))
                                 (send doc set-range-text! (grid-range-top g) (grid-range-left g)
                                       (grid-range-bottom g) (grid-range-right g) (cell-edit-text e))))
                 #:on-clear (lambda (g) (send doc clear-selection!))
                 #:on-key (lambda (e) (dispatch-key-event (send doc get-tab) (rally-key->key-like e)))))
    (set-property! dg 'grow 1)
    (define gv (data-grid-view dg))

    ;; ---- what the window and the document ask ----
    (define/public (get-element) dg)
    (define/public (get-focus-element) gv)
    (define/public (get-grid-view) gv)
    ;; The text changed: repaint, and the header and the selection as the document has them now.
    (define/public (refresh!)
      (set-property! gv 'frozen-rows (frozen))
      (set-data-grid-revision! dg (gensym))
      (show-selection!))
    (define/public (show-selection!)
      (define s (doc-selection))
      (unless (equal? s (grid-view-selection gv))
        (set-property! gv 'selection s)
        (grid-view-scroll-to! gv (grid-selection-end-row s) (grid-selection-end-column s))
        (set-data-grid-revision! dg (gensym))))
    (define/public (focus-grid!)
      (define r (root-of gv))
      (when r (root-focus! r gv)))
    ;; nothing is held outside Rally's tree, which goes with the window
    (define/public (release!) (void))))

(table-view-maker (lambda (doc parent) (new table-grid% [doc doc])))
