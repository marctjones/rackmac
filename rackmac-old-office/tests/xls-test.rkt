#lang racket/base
;; .xls files, read. formulas.xls was made by LibreOffice 24.2 from formulas.xlsx, both made up; what it does not write is made here by hand. None is from Excel.
(require (only-in "../../rackmac-sheets/tests/same-sheets.rkt" check-same-in-xlsx) rackunit racket/file racket/list racket/runtime-path racket/string "../xls.rkt" "../xls-formula.rkt" "../../rackmac-sheets/main.rkt" "../../rackmac-sheets/formula.rkt" "../../rackmac-compound/main.rkt")
(define-runtime-path files "files")
(define (bytes-of name) (file->bytes (build-path files name)))
(define (why bytes) (with-handlers ([exn:fail:user? exn-message]) (read-xls bytes) #f))

(test-case "formulas and looks are those of the file that it was made from"
  (define from (read-sheets (open-workbook (bytes-of "formulas.xlsx"))))
  (define made (read-xls (bytes-of "formulas.xls")))
  (check-equal? (map sheet-name made) (map sheet-name from))
  ;; what LibreOffice itself changed on the way: sheet, row, column
  (define changed '((0 61 0) (0 67 0) (0 215 0) (1 0 4) (1 1 3) (1 1 4) (1 20 0)))
  (define same
    (for*/sum ([(a b k) (in-parallel from made (in-naturals))] [r (sheet-rows a)] [c (sheet-columns a)] #:unless (member (list k r c) changed))
      (check-equal? (cell-content b r c) (cell-content a r c) (format "~a ~a ~a" (sheet-name a) r c))
      (if (string-prefix? (cell-content a r c) "=") 1 0)))
  (check-true (> same 300))
  (define-values (a b) (values (last from) (last made)))
  (check-equal? (list (sheet-hidden-rows b) (sheet-hidden-columns b)) (list (sheet-hidden-rows a) (sheet-hidden-columns a)))
  ;; those that LibreOffice made higher for their words are in the old file only
  (for ([(row high) (in-hash (sheet-heights a))]) (check-equal? (hash-ref (sheet-heights b) row #f) high))
  (for* ([r (sheet-rows a)] [c (sheet-columns a)])
    (check-equal? (cell-text b r c) (cell-text a r c))
    (define-values (x y) (values (look-at a r c (cell-at a r c)) (look-at b r c (cell-at b r c))))
    (check-equal? (list (look-bold? y) (look-italic? y) (look-underline? y) (look-color y) (look-wrap? y) (map border-kind (look-borders y)) (look-size y))
                  (list (look-bold? x) (look-italic? x) (look-underline? x) (look-color x) (look-wrap? x) (map border-kind (look-borders x)) (look-size x)))))

;; ---- by hand ----------------------------------------------------------------------------------------

(define (n2 . all) (apply bytes-append (map (lambda (n) (integer->integer-bytes (bitwise-and n 65535) 2 #f #f)) all)))
(define (n4 n) (integer->integer-bytes n 4 #f #f))
(define (record id . said) (let ([b (apply bytes-append said)]) (bytes-append (n2 id (bytes-length b)) b)))
(define (begins kind) (record #x809 (n2 #x600 kind) (make-bytes 12 0)))
(define end (record 10))
(define (workbook globals . cells)
  (define (first-part place) (bytes-append (begins 5) globals (record #x85 (n4 place) (bytes 0 0 5 0) #"Items") end))
  (write-compound (list (cons "Workbook" (bytes-append (first-part (bytes-length (first-part 0))) (begins 16) (apply bytes-append cells) end)))))
(define (formula row column value steps) (record 6 (n2 row column 0) (real->floating-point-bytes value 8 #f) (n2 0) (n4 0) (n2 (bytes-length steps)) steps))
(define (says . steps) (formula-text (apply bytes-append steps) #"" (book-names (hasheqv 0 "'My sheet'!") (vector "Rate") (hash '(1 . 1) "NETWORKDAYS")) 0 0))

(test-case "formulas that LibreOffice does not write"
  (define moves #xC000)
  (check-equal? (says (bytes #x25) (n2 1 1 moves (+ moves 255)) (bytes #x19 16) (n2 0)) "SUM(2:2)")
  (check-equal? (says (bytes #x25) (n2 0 65535 2 2)) "$C:$C")
  (check-equal? (says (bytes #x24) (n2 0 moves) (bytes #x16 #x1E) (n2 2) (bytes #x22 3) (n2 1)) "IF(A1,,2)")
  (check-equal? (says (bytes #x5A) (n2 0 4 moves) (bytes #x23) (n4 1) (bytes 5)) "'My sheet'!A5*Rate")
  (check-equal? (says (bytes #x39) (n2 1) (n4 1) (bytes #x1E) (n2 1) (bytes #x1E) (n2 5) (bytes #x42 3) (n2 255)) "NETWORKDAYS(1,5)")
  ;; damaged, or something that is not known
  (for ([bad (list #"" (bytes 3) (bytes #x1E 1) (bytes #x24 0) (bytes #x21 255 255) (bytes #x22 100 4 0) (bytes 24 1) (bytes #x3A 9 9 0 0 0 0) (bytes #x1E 1 0 #x1E 1 0))]) (check-false (says bad)))
  (check-false (formula-text (bytes #x20 0 0 0 0 0 0 0) #"" (book-names (hasheqv) (vector) (hash)) 0 0)))

(define (drawing version type . said) (let ([b (apply bytes-append said)]) (bytes-append (n2 version type) (n4 (bytes-length b)) b)))
(test-case "pictures on a sheet, shapes, and the heights that Excel chose"
  (define png (bytes-append #"\211PNG" (make-bytes 40 7)))
  (define (stored kind bytes) (drawing 2 #xF007 (make-bytes 36 0) (drawing 0 kind (make-bytes 17 0) bytes)))
  (define store (drawing 15 #xF000 (drawing 15 #xF001 (stored #xF01E png) (stored #xF01C (make-bytes 40 0)))))
  (define (shape type settings . corners) (drawing 15 #xF004 (drawing (+ 2 (* 16 type)) #xF00A (n4 1025) (n4 #xA00)) settings (drawing 0 #xF010 (n2 2) (apply n2 corners))))
  (define (shows n) (drawing #x23 #xF00B (n2 #x4104) (n4 n) (n2 #x102) (n4 16384)))       ; without its left quarter
  (define drawn
    (drawing 15 #xF002 (drawing 15 #xF003 (drawing 15 #xF004 (drawing 2 #xF00A (n4 1024) (n4 5))) (shape 75 (shows 1) 1 512 2 0 3 512 4 128) (shape 75 (shows 2) 0 0 0 0 1 0 1 0) (shape 75 (shows 9) 0 0 0 0 1 0 1 0) (shape 1 #"" 0 0 0 0 1 0 1 0))))
  (define-values (half other-half) (values (subbytes store 0 60) (subbytes store 60)))
  (define (row n high flags) (record #x208 (n2 n 0 5 high 0 0 flags 0)))
  (define s (first (read-xls (workbook (bytes-append (record #xEB half) (record #x3C other-half)) (record #x225 (n2 0 255)) (row 0 600 0) (row 1 255 0) (row 2 (+ #x8000 900) 0) (record #x27E (n2 0 0 0) (n4 6)) (record #xEC drawn)))))
  (check-equal? (sheet-heights s) (hasheqv 0 48))
  (define-values (one two) (apply values (sheet-pictures s)))
  (check-equal? (placed-picture-picture one) png)
  (check-equal? (placed-picture-crop one) '(1/4 0 0 0))
  (check-equal? (list (placed-picture-row one) (placed-picture-column one)) '(2 1))
  (check-equal? (list (placed-picture-width one) (placed-picture-height one)) (list (* 2 (sheet-width s)) (round (* 5/2 (sheet-height s)))))
  (check-regexp-match #rx"does not show" (placed-picture-picture two))
  (check-equal? (sheet-notes s) '("Shapes on this sheet are not shown."))
  ;; a damaged drawing leaves the cells
  (check-equal? (sheet-rows (first (read-xls (workbook #"" (record #x27E (n2 0 0 0) (n4 6)) (record #xEC (subbytes drawn 0 50)))))) 1))

(test-case "short numbers, one formula of several cells, rows that stay in view, and texts that go on in another record"
  (define texts
    (bytes-append (record #xFC (n4 3) (n4 3) (n2 3) (bytes 0) #"Tea" (n2 6) (bytes 0) #"Cof")
                  (record #x3C (bytes 1) (n2 102 233 101) (n2 2) (bytes 8) (n2 1) #"ab" (n4 0))))
  (define s
    (first (read-xls (workbook texts
                               (record #x23E (n2 #xBC) (make-bytes 16 0)) (record #x41 (n2 1 2 2 1 0))
                               (record #xFD (n2 0 0 0) (n4 0)) (record #xFD (n2 1 0 0) (n4 1)) (record #xFD (n2 2 0 0) (n4 2))
                               (record #xBD (n2 0 1) (n2 0) (n4 (+ (* 4 1250) 3)) (n2 0) (n4 (+ (* 4 7) 2)) (n2 0) (n4 (bitwise-and #xFFFFFFFF (+ (* 4 -3) 2))) (n2 3))
                               (record #x27E (n2 1 1 0) (subbytes (real->floating-point-bytes 0.5 8 #f) 4))
                               (formula 1 4 7.0 (bytes 1 1 0 4 0)) (record #x4BC (n2 1 2) (bytes 4 4 0 2) (n2 9) (bytes #x4C) (n2 0 #xC0FD) (bytes #x1E) (n2 2) (bytes 5))
                               (formula 2 4 9.0 (bytes 1 1 0 4 0))
                               (record #x205 (n2 3 0 0) (bytes 42 1)) (record #x205 (n2 3 1 0) (bytes 1 0))))))
  (check-equal? (for/list ([r 3]) (cell-text s r 0)) '("Tea" "Cof\u0066\u00E9e" "ab"))
  (check-equal? (for/list ([c '(1 2 3)]) (cell-value (cell-at s 0 c))) '(12.5 7 -3))
  (check-equal? (cell-text s 1 1) "0.5")
  (check-equal? (list (cell-content s 1 4) (cell-content s 2 4) (cell-text s 2 4)) '("=B2*2" "=B3*2" "9"))
  (check-equal? (list (sheet-frozen-rows s) (sheet-frozen-columns s) (sheet-grid-lines? s)) '(2 1 #f))
  (check-equal? (map (lambda (c) (cell-value (cell-at s 3 c))) '(0 1)) '(|#N/A| TRUE)))

(test-case "an empty cell that is written before or after the cell itself, and texts that are not there"
  (define s
    (first (read-xls (workbook (record #xFC (n4 3) (n4 3) (n2 3) (bytes 0) #"Tea")
                               (record #xBE (n2 0 0) (n2 0 0 0) (n2 2)) (record #x201 (n2 1 0 0)) (record #xFD (n2 0 1 0) (n4 0)) (record #xFD (n2 1 0 0) (n4 0))
                               (record #x201 (n2 0 1 0)) (record #xFD (n2 2 0 0) (n4 2))))))
  (check-equal? (list (cell-text s 0 1) (cell-text s 1 0) (cell-text s 2 0)) '("Tea" "Tea" ""))
  (check-true (ormap (lambda (n) (regexp-match? #rx"texts are missing" n)) (sheet-notes s))))

(test-case "files that cannot be read say why, and one of today's with an old name opens"
  (check-regexp-match #rx"password" (why (bytes-of "secret.xls")))
  (check-regexp-match #rx"[.]html" (why #"<html><table><tr><td>1</td></tr></table></html>"))
  (check-regexp-match #rx"[.]csv" (why #"Name;Price\r\n"))
  (check-regexp-match #rx"before Excel 97" (why (write-compound '(("Book" . #"abc")))))
  (check-regexp-match #rx"before Excel 97" (why (bytes 9 4 6 0 0 0 16 0 0 0)))
  (check-regexp-match #rx"another Office file" (why (write-compound '(("WordDocument" . #"abc")))))
  (check-equal? (map sheet-name (read-xls (bytes-of "formulas.xlsx"))) (map sheet-name (read-xls (bytes-of "formulas.xls"))))
  (check-equal? (map sheet-name (read-xls (empty-xls-bytes))) '("Sheet1")))

(test-case "a formula with the date of today, and what hangs on it in other sheets and below hidden rows, is worked out as the file opens"
  (define moves #xC000)
  (define (today row column value) (formula row column value (bytes #x21 221 0)))
  (define sheet-names (bytes-append (record #x1AE (n2 2 #x0401)) (record #x17 (n2 1 0 1 1))))
  (define (both place other)
    (bytes-append (begins 5) sheet-names (record #x85 (n4 place) (bytes 0 0 5 0) #"Items") (record #x85 (n4 other) (bytes 1 0 6 0) #"Hidden") end))
  (define shows
    (bytes-append (begins 16) (record #x208 (n2 0 0 5 255 0 0 32 0)) (today 0 0 40000.0)
                  (formula 1 0 0.0 (bytes-append (bytes #x44) (n2 0 moves) (bytes #x1E) (n2 40000) (bytes 4)))                       ; =A1-40000, and row 1 is hidden
                  (formula 2 0 1.0 (bytes-append (bytes #x5A) (n2 0 0 moves) (bytes #x1E) (n2 1) (bytes 3)))                          ; =Hidden!A1+1
                  (formula 3 0 5.0 (bytes-append (bytes #x1E) (n2 1) (bytes #x1E) (n2 1) (bytes 3))) end))
  (define hides (bytes-append (begins 16) (today 0 0 40000.0) end))
  (define first-one (bytes-length (both 0 0)))
  (define all (read-xls (write-compound (list (cons "Workbook" (bytes-append (both first-one (+ first-one (bytes-length shows))) shows hides))))))
  (define s (first all))
  (define day (cell-value (cell-at s 1 0)))
  (check-equal? (length all) 1)
  (check-equal? (for/list ([r 3]) (cell-content s r 0)) '("=A1-40000" "=Hidden!A1+1" "=1+1"))
  (check-true (> day 40001))
  (check-equal? (cell-value (cell-at s 0 0)) (- day 1 40000))
  (check-equal? (cell-value (cell-at s 2 0)) 5 "the rest stays as the file has it"))

(test-case "a sheet with too many cells ends, and says where"
  (define s (first (read-xls (bytes-of "formulas.xls") #:most-cells 100)))
  (check-true (<= (sheet-rows s) 50))
  (check-regexp-match #rx"ends at row" (first (sheet-notes s))))

(test-case "a damaged file is a sentence or sheets, soon"
  (define c (open-compound (bytes-of "formulas.xls")))
  (define good (read-stream c (node-at c '("Workbook"))))
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 609)
    (for ([_ (in-range 300)])
      (define bad (bytes-copy good))
      (for ([_ (in-range (add1 (random 8)))]) (bytes-set! bad (random (bytes-length bad)) (case (random 3) [(0) 255] [(1) 0] [else (random 256)])))
      (define from (current-inexact-milliseconds))
      (with-handlers ([exn:fail? void])
        (for ([s (in-list (read-xls (write-compound (list (cons "Workbook" bad)))))]) (for* ([r (min 30 (sheet-rows s))] [c (min 9 (sheet-columns s))]) (cell-text s r c) (cell-content s r c))))
      (check-true (< (- (current-inexact-milliseconds) from) 3000)))))

(test-case "a copy as a .xlsx file has the same cells, formulas and looks"
  ;; five use names, a sheet that is gone, or ranges put together; and three get theirs from a formula that fills four cells
  (check-regexp-match #rx"^5 formulas are there as their values" (check-same-in-xlsx (read-xls (bytes-of "formulas.xls")) #:formulas-lost 8)))
