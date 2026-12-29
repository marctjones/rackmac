#lang racket/base
;; A workbook of 50,000 rows with a formula in each, in the window but without one on the screen: opening it, a number typed in its middle until the
;; formula beside it shows, a row put in at its top, and Save. Run:
;;   racket rackmac-shell/bench/sheets.rkt [ROWS]
(require "headless.rkt" "made.rkt" racket/list racket/match
         (only-in "../../rally/rally/main.rkt" focus! signal-peek)
         (only-in "../../rally/rally/grid.rkt" grid-view-select! grid-view?)
         (only-in "../../rally/rally/test.rkt" find-all press! type!)
         (only-in "../workspace.rkt" run! run-in-focus! subject-signal))
(define rows (match (current-command-line-arguments) [(vector n) (string->number n)] [_ 50000]))
(define book (large-sheet rows))
(define (grid) (the-shown grid-view?))
(define (says? words) (pair? (find-all shell #:name (regexp (string-append "^" words "$")))))
(define (go! r c) (focus! (grid)) (grid-view-select! (grid) (list 'cell r c)) (settle!))

(printf "Racket ~a. Milliseconds. A sheet of ~a rows.\n" (version) rows)
(define opened
  (for/list ([i 4])
    (define path (put! (format "goods ~a.xlsx" i) book))
    (collect-garbage)
    (define view #f)
    (define time (timed (lambda () (set! view (open! path)) (soon "the sheet" (lambda () (and (grid) (begin (frame!) (says? "Item 2"))))))))
    (settle!)
    (list time view path)))
(row "opening the first" (list (first (first opened))))
(row "opening another" (map first (rest opened)))
(match-define (list _ view path) (last opened))

;; A number is typed; the time is from Enter until the formula beside it shows its double.
(define middle (quotient rows 2))
(define (change! i)
  (go! middle 1)
  (define n (+ 1000000 i))
  (type! shell (number->string n))
  (timed (lambda () (press! shell 'enter) (soon "the formula" (lambda () (frame!) (says? (number->string (* 2 n))))))))
(row "the first change" (list (change! 0)))
(row "a later change" (for/list ([i (in-range 1 11)]) (collect-garbage 'minor) (change! i)))
(row "Save" (for/list ([i (in-range 11 16)]) (void (change! i)) (settle!) (collect-garbage) (timed (lambda () (saved! view path)))))

(define (row-above!)
  (go! 1 0)
  (define before (value-of view))
  (begin0
    (timed (lambda ()
             (when (eq? (run-in-focus! view 'sheet-row-above #:subject (signal-peek subject-signal)) 'failed) (error 'sheets "no row was put in: ~s" (complaints)))
             (soon "the row" (lambda () (not (eq? before (value-of view)))))
             (frame!)))
    (settle!)))
(row "a row put in at the top" (for/list ([_ 3]) (collect-garbage) (row-above!)))
(row "Undo of it" (for/list ([_ 3]) (collect-garbage) (define before (value-of view))
                    (timed (lambda () (void (run! view 'undo)) (soon "Undo" (lambda () (not (eq? before (value-of view))))) (frame!)))))
(for ([c (complaints)]) (eprintf "  ~a\n" c))
(exit 0)
