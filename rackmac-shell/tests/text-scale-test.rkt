#lang racket/base
;; The system's text size, which a person sets for all programs: a sheet's rows and columns are as much larger as the window's text (#967).
(require "isolated.rkt" "support.rkt" rackunit
         (only-in "../../rally/rally/element.rkt" element-ancestors element-descendants element-visible? rect-h)
         (only-in "../../rally/rally/grid.rkt" grid-view? grid-view-cell-rect grid-view-column-width)
         (only-in "../../rally/rally/main.rkt" window-content)
         (only-in "../../rally/rally/private/host/native/driver.rkt" native-window-backend) (only-in "../../rally/rally/private/host/native/test-backend.rkt" test-backend-control)
         (only-in "../../rally/rally/system.rkt" make-system-look)
         (only-in "../../rally/rally/test.rkt" window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../window.rkt")

(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell))
(define (system-text! times) ((test-backend-control (native-window-backend shell)) 'appearance! (make-system-look #:text-scale times)))
(define (grid)
  (frame!)
  (findf (lambda (e) (and (grid-view? e) (andmap element-visible? (cons e (element-ancestors e))))) (element-descendants (window-content shell))))
(define (sizes) (let ([g (grid)]) (list (grid-view-column-width g 0) (rect-h (grid-view-cell-rect g 1 0)))))

(test-case "a sheet grows with the system's text size, and is not changed by it"
  (define view (open-file! (put! "a.csv" "Month,Income\nJanuary,1200\n")))
  (until "the table" grid)
  (define usual (sizes))
  (system-text! 2)
  (until "twice the size" (lambda () (equal? (sizes) (map (lambda (s) (* 2 s)) usual))))
  (check-false (unsaved? view))
  (system-text! 1)
  (until "the usual size" (lambda () (equal? (sizes) usual))))
