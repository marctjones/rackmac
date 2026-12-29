#lang racket/base
;; The place in a file that a part shows in a way of its own (place-left in document-pane.rkt): the sheet and the cell, or the slide, are the same
;; after Rackmac was closed, and in a tab that is opened again.
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/match
         (only-in "../../rally/rally/main.rkt" window-content)
         (only-in "../../rally/rally/grid.rkt" grid-view-active-cell grid-view-select! grid-view?)
         (only-in "../../rally/rally/element.rkt" element-ancestors element-descendants element-visible?)
         (only-in "../../rally/rally/test.rkt" click! find find-all headless-close-box! window-run-frame!)
         (only-in "../../rackmac-pptx/tests/build.rkt" box deck-file shape sheet) (only-in "../../rackmac-sheets/tests/build.rkt" workbook-of)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../session.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell))
(define (close-and-start! [meanwhile void])
  (frame!)
  (headless-close-box! shell)
  (turns)
  (check-equal? (open-views) '())
  (meanwhile)
  (restore-session!)
  (set! shell (open-shell!))
  (frame!))

(define (grid-now)
  (define all (filter (lambda (e) (and (grid-view? e) (andmap element-visible? (cons e (element-ancestors e))))) (element-descendants (window-content shell))))
  (and (pair? all) (last all)))
(define (cell-now) (let ([grid (grid-now)]) (and grid (grid-view-active-cell grid))))
(define (until-cell cell) (until (format "the cell ~a" cell) (lambda () (frame!) (equal? (cell-now) cell))))
(define (scroll-of view) (view-state-scroll (view-of (current-workspace) view)))
(define (kept view place) (until (format "~a is kept" place) (lambda () (frame!) (equal? (scroll-of view) (list 'place place)))))
(define (only-view) (check-equal? (length (open-views)) 1) (car (open-views)))

(define (rows n #:hidden [hidden #f])
  (string-append "<sheetData>"
                 (apply string-append (for/list ([r (in-range 1 (add1 n))])
                                        (format "<row r=\"~a\"~a><c r=\"A~a\"><v>~a</v></c><c r=\"B~a\"><v>~a</v></c></row>" r (if (eqv? r hidden) " hidden=\"1\"" "") r r r (* 2 r))))
                 "</sheetData>"))
(define two-sheets (workbook-of (list (list "Data" "visible" (rows 5)) (list "Costs" "visible" (rows 200 #:hidden 3)))))

;; Goes to B150 of the second sheet, as the person does, and gives the view.
(define (at-costs! name)
  (close-all!)
  (define view (open-file! (put! name two-sheets)))
  (until-cell '(0 . 0))
  (click! (find shell #:role 'tab #:name "Costs"))
  (until "the second sheet" (lambda () (frame!) (grid-now)))
  (grid-view-select! (grid-now) '(cell 148 1))        ; row 3 does not show
  (kept view '("Costs" 149 1))
  view)

(test-case "a workbook comes back at its sheet and cell"
  (void (at-costs! "costs.xlsx"))
  (close-and-start!)
  (until-cell '(148 . 1))
  (check-equal? (scroll-of (only-view)) '(place ("Costs" 149 1)))
  (check-false (unsaved? (only-view))))

(test-case "so does one whose tab is opened again"
  (define view (at-costs! "again.xlsx"))
  (close-all!)
  (frame!)
  (check-equal? (run! #f 'reopen-closed-tab) 'done)
  (void (until-cell '(148 . 1))))

(test-case "a workbook that has other rows or sheets by now opens where it can"
  (void (at-costs! "less.xlsx"))
  (close-and-start! (lambda () (put! "less.xlsx" (workbook-of (list (list "Data" "visible" (rows 5)) (list "Costs" "visible" (rows 148 #:hidden 3)))))))
  (until "a table" (lambda () (frame!) (grid-now)))
  (check-not-false (find shell #:role 'tab #:name "Costs"))
  (void (at-costs! "other.xlsx"))
  (close-and-start! (lambda () (put! "other.xlsx" (workbook-of (list (list "Rent" "visible" (rows 5)))))))
  (void (until-cell '(0 . 0))))

(test-case "a CSV file comes back at its cell, and the place of the table does not trouble its text"
  (close-all!)
  (define view (open-file! (put! "words.csv" "a,b\nc,d\ne,f\n")))
  (until "a table" (lambda () (frame!) (cell-now)))
  (grid-view-select! (grid-now) '(cell 2 1))
  (kept view '("" 2 1))
  (close-and-start!)
  (until-cell '(2 . 1))
  (check-equal? (run! (only-view) 'show-as-text) 'done)
  (frame!)
  (check-false (grid-now))
  (check-equal? (text-in (only-view)) "a,b\nc,d\ne,f\n")
  (check-equal? (run! (only-view) 'show-as-table) 'done)
  (void (until "the table again" (lambda () (frame!) (grid-now)))))

(test-case "a presentation comes back at its slide"
  (close-all!)
  (define deck (deck-file (for/list ([i 4]) (sheet "sld" (shape #:look (box 100 100 300 200) #:body (format "<a:p><a:r><a:t>Point ~a</a:t></a:r></a:p>" i))))))
  (define view (open-file! (put! "talk.pptx" deck)))
  (define (says? words) (frame!) (pair? (find-all shell #:name words)))
  (until "the slides" (lambda () (says? "Slide 1 of 4")))
  (for ([_ 2]) (click! (find shell #:role 'button #:name "Next Slide")))
  (until "the third" (lambda () (says? "Slide 3 of 4")))
  (until "it is kept" (lambda () (frame!) (match (scroll-of view) [(list 'place (list _ 2)) #t] [_ #f])))
  (close-and-start!)
  (until "the third again" (lambda () (says? "Slide 3 of 4")))
  (close-and-start! (lambda () (put! "talk.pptx" (deck-file (list (sheet "sld" (shape #:look (box 100 100 300 200) #:body "<a:p/>")))))))
  (until "the one there is" (lambda () (says? "Slide 1 of 1")))
  (close-all!))
