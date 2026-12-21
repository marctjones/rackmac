#lang racket/base
;; Copy from a surface that is not a document (docs/TEXT-FIRST-SURFACES-DESIGN.md §4): a
;; list-projection<%>'s selected rows (or all of them after Select All), a plain projection's
;; whole text, one line per row and a tab between columns, so a paste into Word or Excel makes a
;; table. Writing the clipboard is a parameter, so tests never touch the real one.
(require racket/class "../projection.rkt" (only-in "../host.rkt" set-clipboard-text!))
(provide copy-projection! projection-clipboard-writer projection-copy-text)

(define projection-clipboard-writer
  (make-parameter (lambda (s time) (set-clipboard-text! s))))

;; What Copy takes from p: its selection, or its whole text when it has no selection model.
(define (projection-copy-text p)
  (if (is-a? p list-projection<%>) (send p projection-selected-text) (send p projection-text)))

;; Puts it on the clipboard; returns it, or #f (and changes nothing) when nothing is selected.
(define (copy-projection! p [time 0])
  (define s (projection-copy-text p))
  (when s ((projection-clipboard-writer) s time))
  s)
