#lang racket/base
;; The painted table for the bench (rackmac/ui/bench-table.rkt): column widths, the shared cell
;; painter and the table painted on a bitmap, and a 'sidebar panel's view driven headless -- rows
;; as a projection, selection by key and across a refresh, Find, Select All, Return, the keys,
;; and a list of a thousand rows.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/string
         "ui-harness.rkt"
         "../rackmac/panel.rkt" "../rackmac/panels.rkt" "../rackmac/ui/panels-gui.rkt" "../rackmac/projection.rkt" "../rackmac/hook.rkt"
         "../rackmac/ui/bench-table.rkt" "../rackmac/ui/panel-view.rkt" "../rackmac/ui/tokens.rkt")

(test-case "columns get their natural widths and the last fills; too wide, they shrink in proportion"
  (check-equal? (fit-column-widths '(50 80) 200) '(50 150))
  (check-equal? (fit-column-widths '(100) 60) '(60))
  (check-equal? (fit-column-widths '(300 100) 200) '(150 50))
  (check-equal? (fit-column-widths '(1000 10) 200) '(198 24) "none below 24 px")
  (check-equal? (fit-column-widths '() 200) '()))

(test-case "table-row-at: rows below the header, nothing above it or past the last row"
  (check-false (table-row-at 5 0 20 22 10) "on the header")
  (check-equal? (table-row-at (+ 20 4 1) 0 20 22 10) 0)
  (check-equal? (table-row-at (+ 20 4 22) 0 20 22 10) 1)
  (check-equal? (table-row-at (+ 20 4 1) 44 20 22 10) 2 "scrolled two rows up")
  (check-false (table-row-at (+ 20 4 (* 22 10) 1) 0 20 22 10) "past the last row"))

(define (hex c) (string-upcase (format "#~a" (apply string-append
                                                      (for/list ([v (list (send c red) (send c green) (send c blue))])
                                                        (let ([s (number->string v 16)]) (if (= 1 (string-length s)) (string-append "0" s) s)))))))

(test-case "the cell painter truncates to its box and draws nothing outside it"
  (define bm (render-bitmap 200 40 (lambda (dc)
                                    (send dc set-brush (token 'bench) 'solid)
                                    (send dc set-pen (token 'bench) 1 'transparent)
                                    (send dc draw-rectangle 0 0 200 40)
                                    (draw-table-cell dc (make-string 200 #\W) 0 0 100 40 #:ink (make-color 255 255 255)))
                            #:background (token 'bench)))
  (define bench (hex (token 'bench)))
  (check-not-equal? (dominant-color bm) "#FFFFFF")
  (check-true (for/or ([x (in-range 8 92)]) (not (equal? (bitmap-pixel-hex bm x 20) bench))) "text inside the box")
  (for ([x (in-range 101 200 3)])
    (check-equal? (bitmap-pixel-hex bm x 20) bench (format "nothing at x=~a, right of the box" x))))

(define (entries . rows) (for/vector ([r rows]) (cons 0 r)))

(test-case "the table paints on the bench in both appearances: header, rule, the selected row's marker"
  (for ([a (in-list appearances)])
    (with-appearance a
      (lambda ()
        (define bm (render-bitmap 240 120
                                  (lambda (dc)
                                    (draw-bench-table dc 240 120 #:headers '("Due" "Task")
                                                      #:entries (entries '("Mon" "File brief") '("Tue" "Call client"))
                                                      #:widths '(80 160) #:selected 1))))
        (check-equal? (dominant-color bm) (hex (token 'bench)) (format "~a: the ground is the bench" a))
        (check-true (for/or ([y (in-range 0 120)]) (equal? (bitmap-pixel-hex bm 1 y) (hex (token 'accent))))
                    (format "~a: the accent marker on the selected row" a))
        (check-true (for/or ([y (in-range 0 120)]) (equal? (bitmap-pixel-hex bm 200 y) (hex (token 'bench-rule))))
                    (format "~a: the header's rule" a))))))

(test-case "an empty table says so"
  (define bm (render-bitmap 240 80 (lambda (dc) (draw-bench-table dc 240 80 #:headers #f #:entries (vector)
                                                                    #:widths '(240) #:empty "Nothing due"))))
  (check-true (> (hash-count (bitmap-colors bm)) 2) "the empty line is drawn"))

;; ---- a 'sidebar panel's view ---------------------------------------------------------------

(define rows-now (list (row 'a '("Mon" "File brief") 'A)
                       (row 'b '("Tue" "Call client") 'B #:children (list (row 'b1 '("" "Send notes") 'B1)))))
(define ran '())
(void (register-panel! 'test-deadlines #:title "Deadlines" #:place 'sidebar
                 #:view (tree-view #:columns '("Due" "Task") #:rows (lambda () rows-now) #:empty "Nothing due"
                                   #:refresh-on '(test-deadlines-changed))
                 #:actions (list (panel-action "Open" (lambda (r) (set! ran (cons (row-key r) ran))) #:default? #t))))
(define fr (new frame% [label "bench test"] [width 320] [height 400]))   ; never shown
(define pv (make-sidebar-panel-view fr 'test-deadlines))
(send fr reflow-container)
(define lst (send pv get-list))

(test-case "the sidebar builder takes only 'sidebar panels"
  (register-panel! 'test-right #:title "Right" #:view (list-view #:rows (lambda () '())))
  (check-exn exn:fail:contract? (lambda () (make-sidebar-panel-view fr 'test-right)))
  (check-exn exn:fail:contract? (lambda () (make-sidebar-panel-view fr 'no-such-panel)))
  (unregister-panel! 'test-right))

(test-case "on the bench the rows are painted, and are a list projection"
  (check-true (is-a? lst bench-table%))
  (check-true (is-a? lst list-projection<%>))
  (check-equal? (send lst projection-title) "Deadlines")
  (check-equal? (send lst projection-text) "Mon\tFile brief\nTue\tCall client\n  \tSend notes")
  (check-equal? (send lst row-count) 3)
  (check-equal? (length (send lst column-widths 300)) 2)
  (check-equal? (apply + (send lst column-widths 300)) 300))

(test-case "selection by key, kept across a refresh; Find, Select All, Return, the arrow keys"
  (send pv select-key! 'b)
  (check-equal? (row-key (send pv selected-row)) 'b)
  (set! rows-now (list (row 'c '("Wed" "Draft") 'C) (row 'b '("Tue" "Call client") 'B)))
  (run-hook 'test-deadlines-changed)
  (check-equal? (send lst row-count) 2)
  (check-equal? (row-key (send pv selected-row)) 'b)
  (check-true (send lst projection-find! "draft"))
  (check-equal? (row-key (send pv selected-row)) 'c)
  (check-false (send lst projection-find! "zebra"))
  (check-equal? (send lst projection-selected-text) "Wed\tDraft")
  (send lst projection-select-all!)
  (check-equal? (send lst projection-selected-text) (send lst projection-text))
  (send pv select-key! 'c)
  (send lst on-char (new key-event% [key-code 'down]))
  (check-equal? (row-key (send pv selected-row)) 'b)
  (send lst on-char (new key-event% [key-code 'home]))
  (check-equal? (row-key (send pv selected-row)) 'c)
  (set! ran '())
  (send pv on-subwindow-char lst (new key-event% [key-code #\return]))
  (check-equal? ran '(c) "Return runs the default action once"))

(test-case "a thousand rows: shown, found and selected quickly"
  (set! rows-now (for/list ([i 1000]) (row i (list (format "Day ~a" i) (format "Task ~a" i)) i)))
  (define t0 (current-inexact-milliseconds))
  (run-hook 'test-deadlines-changed)
  (define bm (render-bitmap 320 300 (lambda (dc) (send lst paint-to-dc dc 320 300))))
  (define ms (- (current-inexact-milliseconds) t0))
  (check-equal? (send lst row-count) 1000)
  (check-true (< ms 1500) (format "a thousand rows took ~a ms to show and paint" ms))
  (check-true (send lst projection-find! "Task 999"))
  (check-equal? (row-key (send pv selected-row)) 999)
  (send lst on-char (new key-event% [key-code 'end]))
  (check-equal? (row-key (send pv selected-row)) 999)
  (check-true (> (send lst get-scroll) 0) "the last row scrolled into view"))

(test-case "a 'sidebar panel is shown only while a sidebar view draws it"
  (set-panel-shown! 'test-deadlines #t)
  (check-true (panel-shown? 'test-deadlines) "the view made above draws it")
  (register-panel! 'test-undrawn #:title "Undrawn" #:place 'sidebar #:view (list-view #:rows (lambda () '())))
  (set-panel-shown! 'test-undrawn #t)
  (check-false (panel-shown? 'test-undrawn) "nothing hosts it, so it does not say it is shown")
  (unregister-panel! 'test-undrawn))

(test-case "unloading the panel's view removes its hooks"
  (send pv dispose!)
  (check-false (panel-shown? 'test-deadlines) "a disposed view no longer draws it")
  (set-panel-shown! 'test-deadlines #f)
  (set! rows-now '())
  (run-hook 'test-deadlines-changed)
  (check-equal? (send lst row-count) 1000)
  (unregister-panel! 'test-deadlines))
