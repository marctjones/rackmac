#lang racket/base
;; Files that show in a way of their own (document-pane.rkt), as the person has them: a CSV file and an Excel file as tables, and pictures. Each is opened
;; through the app and looked for in its window, which is not on the screen. The files are made up here.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list
         (only-in "../../rally/main.rkt" [document-save! save!] grid-view? signal-peek)
         (only-in "../../rally/draw.rkt" fill-rect! picture-pixels render-picture write-picture)
         (only-in "../../rally/element.rkt" element-descendants element-size element-visible? shortcut-mod size-h size-w)
         (only-in "../../rally/host/window.rkt" window-content window-root window-run-frame!)
         (only-in "../../rally/rally-platform/rally/platform/files.rkt" current-files-backend)
         (only-in "../../rally/test.rkt" click! find find-all headless-picture make-headless press! root-focused [type! type-text!])
         (only-in "../../rackmac-sheets/main.rkt" cell-text sheet? sheet-name) (only-in "../../rackmac-sheets/tests/build.rkt" workbook-of)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../pictures.rkt" "../workspace.rkt" (only-in "../window.rkt" open-shell!))

(start-shell!)

;; Asked before anything else, and nothing is opened to find out.
(define seen #f)
(define-command (which-system) #:title "Which" #:help "Says what stands for the system." (set! seen (current-files-backend)))
(void (run! (new-file!) 'which-system))
(unless (and seen (eq? seen (current-files-backend))) (error "a command would reach the real system: see isolated.rkt"))
(close-all!)

(define shell (open-shell!))
(define (opened name bytes) (or (open-file! (put! name bytes)) (error 'opened "~a was not opened: ~a ~a" name asked (messages))))
;; What was computed of the document in the background, once it is there.
(define (computed view key)
  (until key (lambda () (hash-ref (document-record-derived (view-record (current-workspace) view)) key #f))))
(define (frame!) (turns) (window-run-frame! shell))
(define (elements ok?) (filter (lambda (e) (and (ok? e) (element-visible? e))) (element-descendants (window-content shell))))
(define (shown ok?) (frame!) (until "the element that shows it" (lambda () (window-run-frame! shell) (let ([all (elements ok?)]) (and (pair? all) (last all))))))
(define (focused) (frame!) (root-focused (window-root shell)))
(define (says? rx) (frame!) (pair? (find-all shell #:name rx)))
(define (check-room el)
  (check-true (< 100 (size-w (element-size el)) 901))
  (check-true (< 100 (size-h (element-size el)) 701)))
(define reports-before (length (recent-reports 100)))

;; ---- tables -----------------------------------------------------------------------------------------

(test-case "a CSV file is a table, can be shown as text and edited there, and the table follows"
  (define view (opened "Prices.CSV" "Name,Price\r\nTea,3.50\r\nCup,12\r\n"))
  (define s (computed view 'csv-sheet))
  (check-true (sheet? s))
  (check-equal? (cell-text s 1 1) "3.50")
  (check-room (shown grid-view?))
  (check-true (says? #rx"3[.]50"))
  (check-equal? (run! view 'show-as-text) 'done)
  (frame!)
  (check-equal? (elements grid-view?) '())
  (check-equal? (run! view 'edit-text (list (list 0 4 "Item"))) 'done)
  (check-equal? (run! view 'show-as-table) 'done)
  (until "the table of the new text" (lambda () (let ([now (computed view 'csv-sheet)]) (and (sheet? now) (string=? (cell-text now 0 0) "Item")))))
  (void (shown grid-view?))
  (check-true (says? #rx"Item"))
  (save! (file-of view))
  (check-equal? (file->bytes (file "Prices.CSV")) #"Item,Price\r\nTea,3.50\r\nCup,12\r\n")
  (close-all!))

(define book
  (workbook-of (list (list "Budget" "visible" "<sheetData><row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>Rent</t></is></c><c r=\"B1\"><v>1200</v></c></row></sheetData>")
                     (list "Notes" "visible" "<sheetData><row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>Second sheet</t></is></c></row></sheetData>"))))
(test-case "an Excel file is a table with its sheets as tabs, and is not changed"
  (define view (opened "budget.xlsx" book))
  (define sheets (computed view 'excel-sheets))
  (check-equal? (map sheet-name sheets) '("Budget" "Notes"))
  (check-room (shown grid-view?))
  (check-true (says? #rx"Rent"))
  (click! (find shell #:role 'tab #:name "Notes"))
  (check-true (says? #rx"Second sheet"))
  (check-false (unsaved? view))
  (check-equal? (file->bytes (file "budget.xlsx")) book)
  (close-all!))

(test-case "Find goes to a cell"
  (define view (opened "find.csv" "Name,Price\nTea,3.50\nCup,12\n"))
  (void (computed view 'csv-sheet) (shown grid-view?))
  (check-pred grid-view? (focused) "the table has the keyboard as soon as it shows")
  (press! shell (list (shortcut-mod) #\f))
  (frame!)
  (type-text! shell "cup")
  (check-true (says? #rx"^A3$"))
  (close-all!))

(test-case "what is no workbook, or no picture, whatever its name says, is not opened, and the person is told"
  (for ([name '("false.xlsx" "false.png")])
    (check-false (answering "OK" (open-file! (put! name "not at all"))) name)
    (check-true (or (pair? asked) (pair? (messages))) name)))

;; ---- pictures ---------------------------------------------------------------------------------------

;; Red to the left of blue.
(define (two-colours w h) (render-picture w h (lambda (g) (fill-rect! g "#ff0000" 0 0 (/ w 2) h) (fill-rect! g "#0000ff" (/ w 2) 0 (/ w 2) h))))
(define wide (write-picture (two-colours 1600 400)))

(test-case "a picture opens to fit, and the commands zoom it"
  (define view (opened "IMG_1.PNG" wide))
  (check-true (shown-picture? (computed view 'picture-shown)))
  (define el (shown picture-view?))
  (check-room el)
  (check-eq? (focused) el)
  (check-true (says? #rx"1600 \u00D7 400 pixels"))
  (check-equal? (picture-view-size el) 'fit)
  (define (after command) (check-equal? (run! view command) 'done) (frame!) (picture-view-size el))
  (check-= (after 'actual-size) 1 0)
  (check-= (after 'zoom-in) 5/4 0)
  (check-true (says? #rx"^125%$"))
  (check-= (after 'zoom-out) 1 0)
  (check-equal? (after 'fit-picture) 'fit)
  (click! (find shell #:role 'button #:name "Actual Size"))
  (check-= (picture-view-size el) 1 0)
  (check-false (unsaved? view))
  (check-equal? (file->bytes (file "IMG_1.PNG")) wide)
  (close-all!))

(test-case "a damaged picture gets a sentence"
  (define view (opened "damaged.png" (subbytes wide 0 40)))
  (check-true (string? (computed view 'picture-shown)))
  (check-true (says? #rx"damaged"))
  (close-all!))

(test-case "nothing failed in the background"
  (check-equal? (length (recent-reports 100)) reports-before (format "~a" (map report-message (recent-reports 100)))))

;; What a picture's element draws in a pane of this size, by the colour at a place: a list of red, green and blue.
(define (drawn bytes w h)
  (define shown (read-shown-picture bytes))
  (unless (shown-picture? shown) (error 'drawn "~a" shown))
  (define host (make-headless (picture-view shown #:name "Picture") #:width w #:height h))
  (define-values (wide _high pixels) (picture-pixels (headless-picture host)))
  (lambda (x y) (for/list ([i 3]) (bytes-ref pixels (+ i (* 4 (+ x (* y wide))))))))
(define (near? a b) (for/and ([x a] [y b]) (< (abs (- x y)) 12)))
(define-check (check-colour at x y colour)
  (unless (near? (at x y) colour) (fail-check (format "at ~a, ~a: ~a and not ~a" x y (at x y) colour))))

(test-case "a large picture is drawn whole, in the middle"
  (define at (drawn wide 200 200))      ; 200 x 50, from 75 down
  (check-colour at 20 100 '(255 0 0))
  (check-colour at 180 100 '(0 0 255))
  (check-false (near? (at 20 60) '(255 0 0)))
  (check-false (near? (at 20 140) '(255 0 0))))

(test-case "what can be seen through is white"
  (define at (drawn (write-picture (render-picture 100 100 (lambda (g) (fill-rect! g "#ff0000" 0 0 50 100)))) 100 100))
  (check-colour at 20 50 '(255 0 0))
  (check-colour at 80 50 '(255 255 255)))

;; The same JPEG file with what a camera says of how it was held: 6 is a quarter turn to the right.
(define (turned jpeg orientation)
  (define tiff (bytes-append #"MM\0*\0\0\0\b\0\1\1\22\0\3\0\0\0\1\0" (bytes orientation) #"\0\0\0\0\0\0"))
  (define said (bytes-append #"Exif\0\0" tiff))
  (bytes-append (subbytes jpeg 0 2) #"\377\341" (integer->integer-bytes (+ 2 (bytes-length said)) 2 #f #t) said (subbytes jpeg 2)))

(test-case "a photo stands as its camera says"
  (define jpeg (write-picture (two-colours 160 80) 'jpeg))
  (define as-it-is (read-shown-picture (turned jpeg 1)))
  (check-equal? (list (shown-picture-width as-it-is) (shown-picture-height as-it-is)) '(160 80))
  (define right (read-shown-picture (turned jpeg 6)))
  (check-equal? (list (shown-picture-width right) (shown-picture-height right)) '(80 160))
  (define at (drawn (turned jpeg 6) 80 160))
  (check-colour at 40 30 '(255 0 0))
  (check-colour at 40 130 '(0 0 255)))
