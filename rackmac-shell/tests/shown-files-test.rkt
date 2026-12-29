#lang racket/base
;; Files that show in a way of their own (document-pane.rkt), as the person has them: a CSV file and a .xlsx file as tables, and pictures. Each is opened
;; through the app and looked for in its window, which is not on the screen. The files are made up here.
(require "isolated.rkt" "part-code.rkt" "support.rkt" rackunit net/base64 racket/file racket/list racket/runtime-path racket/string
         (only-in "../../rally/rally/main.rkt" canvas? signal-peek)
         (only-in "../../rally/rally/documents.rkt" [document-save! save!] document-path document-save-as!)
         (only-in "../../rally/rally/grid.rkt" cell-border-bottom cell-border-left cell-border-top cell-line-color cell-line-kind cell-line-width cell-style-border cell-style-overflow? cell-style-text grid-source-cell grid-source-cell-style grid-view-cell-rect grid-view?)
         (only-in "../../rally/rally/draw.rkt" fill-rect! picture-pixels rect-h rect-w rect-x rect-y render-picture write-picture)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds element-ancestors element-descendants element-size element-visible? property shortcut-mod size-h size-w)
         (only-in "../../rally/rally/main.rkt" window-content window-root) (only-in "../../rally/rally/test.rkt" window-run-frame!)
         (only-in "../../rally/rally/platform/files.rkt" current-files-backend test-files-calls)
         (only-in "../../rally/rally/test.rkt" click! find find-all headless-frame! make-headless press! root-focused root-pointer! root-width [type! type-text!])
         (only-in "../../rally/rally/private/drawing/drawing-backend.rkt" drawing-backend-read-frame frame-backend)
         (only-in "../../rally/rally/private/host/native/driver.rkt" native-window-frame)
         (only-in "../../rackmac-sheets/main.rkt" cell-text open-workbook placed-chart-chart read-sheets sheet-charts sheet? sheet-name) (only-in "../../rackmac-mail/tests/build.rkt" attached-file attached-message message-file person-of) (only-in "../../rackmac-sheets/tests/build.rkt" chart-parts picture-parts chart-xml workbook-of)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-properties property-set->list) (only-in "../../rally/rally/editor.rkt" text-style-family text-style-size decoration-set->list decoration-spec inline-image? selection-cursor shown-as-content shown-as?) "../chart-paint.rkt" (only-in "../slide-text.rkt" families) "../file-names.rkt" "../files.rkt" (only-in "../mail.rkt" read-mail-document) "../pictures.rkt" "../workspace.rkt" (only-in "../window.rkt" open-shell!))

(define-runtime-path old-word-file "../../rackmac-old-office/tests/files/rich.doc")
(define-runtime-path old-pages-file "../../rackmac-old-office/tests/files/pages.doc")
(start-shell!)
(part-names 'pictures "place.rkt" fit-zoom start-of)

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
(define (elements ok?) (filter (lambda (e) (and (ok? e) (element-visible? e) (andmap element-visible? (element-ancestors e)))) (element-descendants (window-content shell))))
(define (shown ok?) (frame!) (until "the element that shows it" (lambda () (window-run-frame! shell) (let ([all (elements ok?)]) (and (pair? all) (last all))))))
(define (picture-view? e) (with-handlers ([exn:fail? (lambda (_) #f)]) (property e 'picture-zoom) #t))
(define (picture-view-size e) (property e 'picture-zoom))
(define (focused) (frame!) (root-focused (window-root shell)))
(define (says? rx) (frame!) (pair? (find-all shell #:name rx)))
(define (check-room el)
  (check-true (< 100 (size-w (element-size el)) 901))
  (check-true (< 100 (size-h (element-size el)) 701)))
;; Of what went wrong; that something took a while says only how busy the machine was.
(define (failures) (for/list ([r (in-list (recent-reports 100))] #:unless (eq? (report-level r) 'slow)) (report-message r)))
(define failures-before (failures))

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
(test-case "a .xlsx file is a table with its sheets as tabs, and is not changed"
  (define view (opened "budget.xlsx" book))
  (define sheets (computed view 'xlsx-sheets))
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

(define (near? a b) (for/and ([x a] [y b]) (< (abs (- x y)) 12)))
(define-check (check-colour at x y colour)
  (unless (near? (at x y) colour) (fail-check (format "at ~a, ~a: ~a and not ~a" x y (at x y) colour))))

;; ---- charts -----------------------------------------------------------------------------------------

(define (points . all) (string-append* (for/list ([v (in-list all)] [i (in-naturals)]) (format "<c:pt idx=\"~a\"><c:v>~a</c:v></c:pt>" i v))))
(define (colored fill) (format "<c:spPr><a:solidFill><a:srgbClr val=\"~a\"/></a:solidFill></c:spPr>" fill))
(define (series-xml i look categories . all)
  (format "<c:ser><c:idx val=\"~a\"/><c:tx><c:v>Series</c:v></c:tx>~a<c:cat><c:strLit>~a</c:strLit></c:cat><c:val><c:numLit>~a</c:numLit></c:val></c:ser>" i look (apply points categories) (apply points all)))
(define columns (chart-xml (format "<c:barChart><c:barDir val=\"col\"/>~a<c:gapWidth val=\"0\"/></c:barChart>" (series-xml 0 (colored "FF0000") '("North" "South") 10 10))))
(define pie (chart-xml (format "<c:pieChart>~a</c:pieChart>" (series-xml 0 (format "<c:dPt><c:idx val=\"0\"/>~a</c:dPt><c:dPt><c:idx val=\"1\"/>~a</c:dPt>" (colored "FF0000") (colored "0000FF")) '("A" "B") 1 1))))
(define rent "<sheetData><row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>Rent</t></is></c></row></sheetData>")
(define (book-with cells . charts) (workbook-of (list (list "Data" "visible" cells)) #:more (apply chart-parts charts)))
(define (drawn-chart? el) (and (canvas? el) (< 100 (size-w (element-size el)) 901) (< 100 (size-h (element-size el)) 701)))

(test-case "cells have the file's font, as large as in Excel, where it or a stand-in is there"
  (define styles (string-append "<fonts><font><sz val=\"11\"/><name val=\"Calibri\"/></font><font><sz val=\"22\"/><name val=\"No Such Font\"/></font></fonts><fills/><borders/>"
                                "<cellXfs><xf numFmtId=\"0\" fontId=\"0\"/><xf numFmtId=\"0\" fontId=\"1\"/></cellXfs>"))
  (define cells "<sheetData><row r=\"1\"><c r=\"A1\"><v>1</v></c><c r=\"B1\" s=\"1\"><v>2</v></c></row></sheetData>")
  (computed (opened "fonts.xlsx" (workbook-of (list (list "Data" "visible" cells)) #:styles styles)) 'xlsx-sheets)
  (define (text-look column) (cell-style-text (grid-source-cell-style (property (shown grid-view?) 'source) 0 column)))
  (check-equal? (text-style-family (text-look 0)) "Calibri")
  (check-= (* 13 (text-style-size (text-look 0))) (* 11 4/3) 0.01)
  (check-equal? (list (text-style-family (text-look 1)) (text-style-size (text-look 1))) '(#f 2)))

(test-case "cells have the file's borders, and words go on over empty cells while numbers do not"
  (define styles (string-append "<fonts><font/></fonts><fills><fill/><fill/><fill><patternFill patternType=\"solid\"><fgColor rgb=\"FFFFFF00\"/></patternFill></fill></fills>"
                                "<borders><border/><border><top style=\"thin\"><color rgb=\"FF000000\"/></top><bottom style=\"thick\"><color rgb=\"FFFF0000\"/></bottom></border></borders>"
                                "<cellXfs><xf/><xf borderId=\"1\"/><xf borderId=\"1\" fillId=\"2\"/><xf><alignment wrapText=\"1\"/></xf></cellXfs>"))
  (define (words at style) (format "<c r=\"~a\" s=\"~a\" t=\"inlineStr\"><is><t>A title that is longer than its column</t></is></c>" at style))
  (define cells (string-append "<sheetData><row r=\"1\">" (words "A1" 0) "<c r=\"C1\"><v>2</v></c><c r=\"D1\" s=\"1\"><v>3</v></c><c r=\"E1\" s=\"2\"/></row><row r=\"2\">" (words "A2" 3) "</row></sheetData>"))
  (computed (opened "borders.xlsx" (workbook-of (list (list "Data" "visible" cells)) #:styles styles)) 'xlsx-sheets)
  (define (style r c) (grid-source-cell-style (property (shown grid-view?) 'source) r c))
  (check-true (cell-style-overflow? (style 0 0)))
  (check-false (cell-style-overflow? (style 1 0)))
  (check-false (let ([s (style 0 2)]) (and s (cell-style-overflow? s))))
  (define (lines r c)
    (define b (cell-style-border (style r c)))
    (for/list ([its (list (cell-border-top b) (cell-border-bottom b) (cell-border-left b))]) (and its (list (cell-line-width its) (cell-line-color its) (cell-line-kind its)))))
  ;; black is the window's ink, but on a fill it stays what it is
  (check-equal? (lines 0 3) '((1 #f solid) (3 "#ff0000" solid) #f))
  (check-equal? (lines 0 4) '((1 "#000000" solid) (3 "#ff0000" solid) #f))
  (computed (opened "words.csv" "A title that is long,,7\n") 'csv-sheet)
  (check-true (cell-style-overflow? (style 0 0)))
  (check-false (style 0 2)))

(test-case "a number that has no room in its column is never cut: General leaves out decimals, and others are #s until the column is wide enough"
  (define (cells . all) (string-append "<cols><col min=\"1\" max=\"1\" width=\"6\" customWidth=\"1\"/></cols><sheetData>" (apply string-append all) "</sheetData><mergeCells count=\"1\"><mergeCell ref=\"A5:B5\"/></mergeCells>"))
  (define (row n value) (format "<row r=\"~a\"><c r=\"A~a\"><v>~a</v></c></row>" n n value))
  (computed (opened "narrow.xlsx" (workbook-of (list (list "Data" "visible" (cells (row 1 1234567890) (row 2 "0.333333333333") (row 3 12) (row 4 -1234567.25) (row 5 1234567890)))))) 'xlsx-sheets)
  (define grid (shown grid-view?))
  (define (text r) (grid-source-cell (property grid 'source) r 0))
  (check-regexp-match #rx"^#+$" (text 0))
  (check-regexp-match #rx"^0[.]33+$" (text 1))
  (check-true (< (string-length (text 1)) 12))
  (check-equal? (text 2) "12")
  (check-regexp-match #rx"^#+$" (text 3))
  (check-equal? (text 4) "1234567890")
  ;; as a double click on its edge does: the column fits what shows, and that is as wide as the number
  (define edge (grid-view-cell-rect grid 0 0))
  (define at (element-absolute-bounds grid))
  (for ([type (in-list '(pointer-move pointer-down pointer-up pointer-down pointer-up))] [clicks (in-list '(1 1 1 2 2))])
    (root-pointer! (window-root shell) type (+ (rect-x at) (rect-x edge) (rect-w edge) -1) (+ (rect-y at) (/ (rect-y edge) 2)) #:clicks clicks))
  (until "the number" (lambda () (window-run-frame! shell) (equal? (text 0) "1234567890")))
  (check-regexp-match #rx"^0[.]33333333+$" (text 1))
  ;; a tab that closes right after asks about it
  (define view (last (open-views)))
  (answering "Cancel" (close-file! view))
  (check-true (unsaved? view)))

;; The colour of a point of the window: a list of red, green and blue.
(define (colour-at across k pixels x y) (for/list ([i 3]) (bytes-ref pixels (+ i (* 4 (+ (inexact->exact (floor (* k x))) (* (inexact->exact (floor (* k y))) across)))))))
(test-case "a sheet whose file hides the grid lines has none, and one beside it has them"
  (define cells "<sheetData><row r=\"1\"><c r=\"A1\"><v>1</v></c></row></sheetData>")
  (define hides (string-append "<sheetViews><sheetView showGridLines=\"0\" workbookViewId=\"0\"/></sheetViews>" cells))
  (define (colours-of name cells)      ; how many colours there are along the right edge and round it of a cell in the middle
    (computed (opened name (workbook-of (list (list "Data" "visible" cells)))) 'xlsx-sheets)
    (define grid (shown grid-view?))
    (window-run-frame! shell)
    (define frame (native-window-frame shell))
    (define-values (across _high pixels) (picture-pixels ((drawing-backend-read-frame (frame-backend frame)) frame)))
    (define (at x y) (colour-at across (/ across (root-width (window-root shell))) pixels x y))
    (define r (element-absolute-bounds grid))
    (define cell (grid-view-cell-rect grid 4 1))
    (define y (+ (rect-y r) (rect-y cell) (/ (rect-h cell) 2)))
    (length (remove-duplicates (for/list ([x (in-range -4 5)]) (at (+ (rect-x r) (rect-x cell) (rect-w cell) x) y)))))
  (check-equal? (colours-of "lines.xlsx" cells) 2)
  (check-equal? (colours-of "bare.xlsx" hides) 1))

(test-case "the charts of a sheet show beside its table, and can be hidden"
  (define view (opened "charts.xlsx" (book-with rent columns pie (chart-xml "<c:radarChart/>"))))
  (void (computed view 'xlsx-sheets))
  (check-room (shown grid-view?))
  (check-true (pair? (elements drawn-chart?)))
  (check-true (says? #rx"^Column chart. Series: North 10, South 10$"))
  (check-true (says? #rx"^Chart at C2$"))
  (check-true (says? #rx"radar chart"))
  (check-pred grid-view? (focused))
  (click! (find shell #:role 'button #:name "Hide Charts"))
  (frame!)
  (check-equal? (elements drawn-chart?) '())
  (check-room (shown grid-view?))
  (close-all!))

(test-case "the pictures of a sheet show beside its table"
  (define red (write-picture (render-picture 400 200 (lambda (g) (fill-rect! g "#ff0000" 0 0 400 200)))))
  (define view (opened "pictures.xlsx" (workbook-of (list (list "Data" "visible" rent)) #:more (picture-parts (list "a.png" red 0 "Our logo") (list "b.wmf" #"none" 5 "") (list "c.png" #"\211PNG" 9 "")))))
  (void (computed view 'xlsx-sheets))
  (check-room (shown grid-view?))
  (for ([words '(#rx"^Picture at B1$" #rx"^Our logo$" #rx"^Rackmac cannot show pictures of the kind .wmf" #rx"^Picture at B10$")]) (check-true (says? words) (object-name words)))
  (define el (shown (lambda (e) (and (canvas? e) (< 100 (size-w (element-size e)))))))
  (check-true (<= 20 (size-h (element-size el)) 30))
  (click! (find shell #:role 'button #:name "Hide Pictures"))
  (check-false (says? #rx"^Our logo$"))
  (close-all!))

(test-case "of a cropped picture only what the file leaves of it shows"
  (define halves (write-picture (render-picture 400 200 (lambda (g) (fill-rect! g "#ff0000" 0 0 200 200) (fill-rect! g "#0000ff" 200 0 200 200)))))
  (define (colours said)
    (computed (opened "cropped.xlsx" (workbook-of (list (list "Data" "visible" rent)) #:more (picture-parts (list "a.png" halves 0 "Our logo" said)))) 'xlsx-sheets)
    (define el (shown (lambda (e) (and (canvas? e) (< 100 (size-w (element-size e)))))))
    (define r (element-absolute-bounds el))
    (define (look)
      (window-run-frame! shell)
      (define frame (native-window-frame shell))
      (define-values (across _high pixels) (picture-pixels ((drawing-backend-read-frame (frame-backend frame)) frame)))
      (for/list ([x '(10 45)]) (colour-at across (/ across (root-width (window-root shell))) pixels (+ (rect-x r) x) (+ (rect-y r) 10))))
    (define its (until "the picture" (lambda () (turns) (let ([all (look)]) (and (member (first all) '((255 0 0) (0 0 255))) all)))))
    (close-all!)
    its)
  (check-equal? (colours "") '((255 0 0) (0 0 255)))
  (check-equal? (colours "<a:srcRect l=\"50000\"/>") '((0 0 255) (0 0 255))))

(test-case "a sheet with nothing but a chart shows it as large as the pane"
  (define view (opened "chart.xlsx" (book-with "<sheetData/>" columns)))
  (void (computed view 'xlsx-sheets))
  (define el (shown drawn-chart?))
  (check-true (> (size-w (element-size el)) 700))
  (check-equal? (elements grid-view?) '())
  (close-all!))

;; The colour at a place of a chart that is drawn 200 by 200: a list of red, green and blue.
(define (chart-drawn xml)
  (define c (placed-chart-chart (first (sheet-charts (first (read-sheets (open-workbook (book-with rent xml))))))))
  (define-values (wide _high pixels) (picture-pixels (render-picture 200 200 (lambda (g) (paint-chart! g c 0 0 200 200 #:ground "#ffffff")))))
  (lambda (x y) (for/list ([i 3]) (bytes-ref pixels (+ i (* 4 (+ x (* y wide))))))))

(test-case "charts are drawn: columns, a pie, a line, bars that lie, points, and a ring"
  (define at (chart-drawn columns))
  (check-colour at 100 150 '(255 0 0))
  (check-colour at 1 1 '(255 255 255))
  (define round (chart-drawn pie))
  (check-colour round 150 100 '(255 0 0))      ; from the top to the right
  (check-colour round 50 100 '(0 0 255))
  (check-colour round 2 2 '(255 255 255))
  (define ring (chart-drawn (regexp-replace* #rx"pieChart" pie "doughnutChart")))
  (check-colour ring 100 100 '(255 255 255))
  (check-colour ring 170 100 '(255 0 0))
  (define lying (chart-drawn (chart-xml (format "<c:barChart><c:barDir val=\"bar\"/>~a<c:gapWidth val=\"0\"/></c:barChart>" (series-xml 0 (colored "FF0000") '("North" "South") 1 10)))))
  (check-colour lying 110 50 '(255 0 0))       ; the first is at the bottom
  (check-colour lying 110 140 '(255 255 255))
  (define (some-of? at color) (for*/or ([x (in-range 200)] [y (in-range 200)]) (near? (at x y) color)))
  (define red-line "<c:spPr><a:ln w=\"38100\"><a:solidFill><a:srgbClr val=\"FF0000\"/></a:solidFill></a:ln></c:spPr>")
  (for ([smooth '("" "<c:smooth val=\"1\"/>")])
    (check-true (some-of? (chart-drawn (chart-xml (format "<c:lineChart>~a</c:lineChart>" (series-xml 0 (string-append red-line smooth) '("a" "b" "c") 1 9 4)))) '(255 0 0))))
  (check-true (some-of? (chart-drawn (chart-xml (format "<c:scatterChart><c:ser>~a<c:xVal><c:numLit>~a</c:numLit></c:xVal><c:yVal><c:numLit>~a</c:numLit></c:yVal></c:ser></c:scatterChart>" red-line (points 1 2) (points 3 4)))) '(255 0 0))))

(test-case "a chart is drawn where the file puts it, and words that have no room are turned and not left out"
  (define (inked at x0 y0 x1 y1) (for*/sum ([x (in-range x0 x1)] [y (in-range y0 y1)] #:unless (near? (at x y) '(255 255 255))) 1))
  (define (placed names more [turn #f])
    (define xml (chart-xml (string-append (format "<c:barChart>~a<c:gapWidth val=\"0\"/><c:axId val=\"1\"/><c:axId val=\"2\"/></c:barChart>" (apply series-xml 0 (colored "FF0000") names (map (lambda (_) 10) names)))
                                          "<c:catAx><c:axId val=\"1\"/><c:axPos val=\"b\"/>" (if turn (format "<c:txPr><a:bodyPr rot=\"~a\"/><a:p/></c:txPr>" turn) "") "</c:catAx><c:valAx><c:axId val=\"2\"/><c:scaling><c:max val=\"10\"/></c:scaling><c:axPos val=\"l\"/></c:valAx>")))
    (chart-drawn (string-replace xml "<c:layout/>" (format "<c:layout><c:manualLayout><c:layoutTarget val=\"inner\"/><c:xMode val=\"edge\"/><c:yMode val=\"edge\"/>~a</c:manualLayout></c:layout>" more))))
  (define at (placed '("Aa" "Bb") "<c:x val=\"0.5\"/><c:y val=\"0.25\"/><c:w val=\"0.4\"/><c:h val=\"0.5\"/>"))
  (for ([p '((104 54) (176 54) (104 146) (176 146))]) (check-colour at (first p) (second p) '(255 0 0)))
  (for ([p '((90 120) (190 100) (140 40))]) (check-colour at (first p) (second p) '(255 255 255)))
  (define names (for/list ([_ 8]) "Netherlands"))
  (define half "<c:x val=\"0.1\"/><c:y val=\"0.1\"/><c:w val=\"0.8\"/><c:h val=\"0.4\"/>")
  ;; eight names 20 apart, each at 30, 50 and so on. Upright, each has its own strip of ink, longer than a line is high, within the picture
  (define upright (placed names half "-5400000"))
  (for ([i 8])
    (define x (+ 20 (* 20 i)))
    (check-true (> (inked upright x 104 (+ x 20) 125) 10) (format "~a" i))
    (check-true (> (inked upright x 135 (+ x 20) 160) 10) (format "~a" i)))
  ;; slanted, which they are by themselves too, they end at their places and come from the lower left; or begin there and go to the lower right
  (for ([turn '(#f "-2700000" "2700000")] [aside '(-1 -1 1)])
    (define many (placed names half turn))
    (for ([i (if (= aside 1) (in-range 0 6) (in-range 2 8))])
      (define x (+ 30 (* 20 i)))
      (check-true (> (inked many (- x 8) 104 (+ x 8) 114) 5) (format "~a ~a" turn i))
      (define far (+ x (* aside 30)))
      (check-true (> (inked many (- far 8) 128 (+ far 8) 140) 5) (format "~a ~a" turn i)))
    (define beyond (if (= aside 1) 0 184))
    (check-equal? (inked many beyond 115 (+ beyond 16) 190) 0 "nothing at the other side"))
  (define many (placed names half))
  (check-equal? (inked many 0 190 200 200) 0))

(define (count-of at color [x0 0] [x1 200]) (for*/sum ([x (in-range x0 x1)] [y (in-range 200)] #:when (near? (at x y) color)) 1))

(test-case "areas: the one behind shows above the one before it, and they stand on each other where the file says so"
  (define (areas grouping)
    (chart-drawn (chart-xml (format "<c:areaChart><c:grouping val=\"~a\"/>~a~a</c:areaChart>" grouping (series-xml 0 (colored "FF0000") '("a" "b" "c") 9 9 9) (series-xml 1 (colored "0000FF") '("a" "b" "c") 3 3 3)))))
  (define plain (areas "standard"))
  (check-colour plain 110 100 '(255 0 0))
  (check-colour plain 110 175 '(0 0 255))
  (check-true (> (count-of plain '(255 0 0)) (count-of plain '(0 0 255)) 1000))
  (define stacked (areas "stacked"))
  (check-colour stacked 110 150 '(255 0 0))        ; the first one is at the bottom
  (check-colour stacked 110 60 '(0 0 255))
  (define parts (areas "percentStacked"))
  (check-colour parts 110 40 '(0 0 255))
  (check-colour parts 110 150 '(255 0 0))
  ;; a series that ends before the others goes down to zero
  (for* ([grouping '("standard" "stacked" "percentStacked")] [said '("" "<c:dLbls><c:showVal val=\"1\"/></c:dLbls>")] [blanks '("gap" "zero" "span")])
    (define at
      (chart-drawn (chart-xml #:more "" (format "<c:areaChart><c:grouping val=\"~a\"/>~a~a</c:areaChart></c:plotArea><c:dispBlanksAs val=\"~a\"/><c:plotArea>" grouping
                                                (series-xml 0 (string-append (colored "FF0000") said) '("a" "b" "c") 9 9 9) (series-xml 1 (string-append (colored "0000FF") said) '("a" "b" "c") 5 5) blanks))))
    (check-true (> (count-of at '(255 0 0)) 500) (format "~a ~a ~a" grouping said blanks))
    (check-true (> (count-of at '(0 0 255)) 500) (format "~a ~a ~a" grouping said blanks))))

(test-case "slices stand apart, with the ground between them, and a label is where the file puts it, inside the chart"
  (define (sliced more) (chart-drawn (string-replace pie "<c:cat>" (string-append more "<c:cat>"))))
  (define apart (sliced "<c:explosion val=\"50\"/>"))
  (check-colour apart 100 100 '(255 255 255))
  (check-colour apart 160 100 '(255 0 0))
  (check-colour apart 40 100 '(0 0 255))
  (define (labelled x)
    (sliced (format (string-append "<c:dLbls><c:dLbl><c:idx val=\"0\"/><c:layout><c:manualLayout><c:xMode val=\"edge\"/><c:yMode val=\"edge\"/><c:x val=\"~a\"/><c:y val=\"0\"/></c:manualLayout></c:layout></c:dLbl>"
                                   "<c:txPr><a:p><a:pPr><a:defRPr sz=\"1200\"><a:solidFill><a:srgbClr val=\"00FF00\"/></a:solidFill></a:defRPr></a:pPr></a:p></c:txPr><c:showSerName val=\"1\"/></c:dLbls>") x)))
  (define (green at x0 x1) (count-of at '(0 255 0) x0 x1))
  (define left (labelled 0))
  (define beyond (labelled 1))
  (define (top at) (lambda (x y) (if (< y 14) (at x y) '(255 255 255))))
  (check-true (> (green (top left) 0 60) 5))
  (check-equal? (green (top left) 100 200) 0)
  (check-true (> (green (top beyond) 100 199) 5)))

(test-case "a line has a line in the legend, and a chart its frame"
  (define red-line "<c:spPr><a:ln w=\"38100\"><a:solidFill><a:srgbClr val=\"FF0000\"/></a:solidFill></a:ln></c:spPr>")
  (define (with-legend body) (string-replace (chart-xml (string-append body "</c:plotArea><c:legend><c:legendPos val=\"b\"/></c:legend><c:plotArea>"))
                                             "</c:chartSpace>" (string-append red-line "</c:chartSpace>")))
  (define (rows-of at) (for/sum ([y (in-range 175 196)]) (if (for/or ([x (in-range 10 190)]) (near? (at x y) '(0 0 255))) 1 0)))
  (define blue-line "<c:spPr><a:ln w=\"9525\"><a:solidFill><a:srgbClr val=\"0000FF\"/></a:solidFill></a:ln></c:spPr>")
  (define line (chart-drawn (with-legend (format "<c:lineChart>~a</c:lineChart>" (series-xml 0 blue-line '("a" "b") 5 6)))))
  (define bars (chart-drawn (with-legend (format "<c:barChart>~a</c:barChart>" (series-xml 0 (colored "0000FF") '("a" "b") 5 6)))))
  (check-true (< 0 (rows-of line) (rows-of bars)))
  (for ([p '((1 100) (198 100) (100 1) (100 198))]) (check-colour line (first p) (second p) '(255 0 0))))

(test-case "a font that is not there has one of its kind in its place"
  (for ([name '("Lucida Sans Unicode" "Courier New" "Source Code Pro" "Fira Code" "Georgia" "Encode Sans" "Wingdings" "Century Gothic" "Century Schoolbook")]
        [kind '(sans-serif monospace monospace monospace serif sans-serif sans-serif sans-serif serif)])
    (check-equal? (last (families name)) kind name)))

;; Everything round and in a chart at once.
(test-case "titles, legends, names of axes, values at the points, a second axis and bars on each other are drawn"
  (define said "<c:dLbls><c:showSerName val=\"1\"/><c:showCatName val=\"1\"/><c:showVal val=\"1\"/><c:showPercent val=\"1\"/></c:dLbls>")
  (define (title words) (format "<c:title><c:tx><c:rich><a:p><a:r><a:t>~a</a:t></a:r></a:p></c:rich></c:tx></c:title>" words))
  (define (ax kind id place more) (format "<c:~a><c:axId val=\"~a\"/><c:scaling>~a</c:scaling><c:axPos val=\"~a\"/><c:majorGridlines/>~a</c:~a>" kind id more place (title "Axis") kind))
  (define names '("North" "South" "A very long name of a place that has no room" ""))
  (define (with place area) (chart-xml #:more (title "The title") (string-append area "</c:plotArea><c:legend><c:legendPos val=\"" place "\"/></c:legend><c:plotArea>")))
  (define (one place dir grouping scaling)
    (with place
      (format "<c:barChart><c:barDir val=\"~a\"/><c:grouping val=\"~a\"/>~a~a<c:axId val=\"1\"/><c:axId val=\"2\"/></c:barChart><c:lineChart><c:marker val=\"1\"/>~a<c:axId val=\"1\"/><c:axId val=\"3\"/></c:lineChart>~a~a~a"
              dir grouping (series-xml 0 (string-append (colored "FF0000") said) names 5 8 6 7) (series-xml 1 (string-append (colored "00FF00") said) names 3 -4 5 6)
              (series-xml 2 said names 100 300 200 50) (ax "catAx" 1 "b" scaling) (ax "valAx" 2 "l" scaling) (ax "valAx" 3 "r" ""))))
  (define (red-in at) (for*/sum ([x (in-range 200)] [y (in-range 200)] #:when (near? (at x y) '(255 0 0))) 1))
  (for* ([place '("r" "l" "t" "b" "tr")] [dir '("col" "bar")] [grouping '("clustered" "stacked" "percentStacked")])
    (check-true (> (red-in (chart-drawn (one place dir grouping ""))) 50) (format "~a ~a ~a" place dir grouping)))
  (for ([scaling '("<c:orientation val=\"maxMin\"/>" "<c:logBase val=\"10\"/>" "<c:min val=\"7\"/><c:max val=\"2\"/>")])
    (check-true (> (red-in (chart-drawn (one "b" "col" "clustered" scaling))) 0) scaling))
  (for ([kind '("pieChart" "doughnutChart")])
    (check-true (> (red-in (chart-drawn (with "r" (format "<c:~a>~a</c:~a>" kind (series-xml 0 (string-append (colored "FF0000") said) names 5 8 6 7) kind)))) 50) kind)))

;; ---- pictures ---------------------------------------------------------------------------------------

;; Red to the left of blue.
(define (two-colours w h) (render-picture w h (lambda (g) (fill-rect! g "#ff0000" 0 0 (/ w 2) h) (fill-rect! g "#0000ff" (/ w 2) 0 (/ w 2) h))))
(define wide (write-picture (two-colours 1600 400)))

(test-case "a picture opens to fit, and the commands zoom it"
  (define view (opened "IMG_1.PNG" wide))
  (check-true (shown-picture? (second (computed view 'picture-shown))))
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
  (check-true (string? (second (computed view 'picture-shown))))
  (check-true (says? #rx"damaged"))
  (close-all!))


(test-case "a picture whose file ends too early shows, and it is said"
  (define its (write-picture (render-picture 60 40 (lambda (g) (fill-rect! g "#336699" 0 0 60 40))) 'jpeg))
  (define view (opened "broken-off.jpg" (subbytes its 0 (- (bytes-length its) 4))))
  (check-false (string? (second (computed view 'picture-shown))))
  (check-true (says? #rx"Not shown: the rest of it"))
  (close-all!))

;; ---- saved mail -------------------------------------------------------------------------------------

(define (mail-lines . all) (string-append (string-join all "\r\n") "\r\n"))
(define (attached name type content) (list "--b" (format "Content-Type: ~a" type) (format "Content-Disposition: attachment; filename=\"~a\"" name) "Content-Transfer-Encoding: base64" "" (bytes->string/latin-1 (base64-encode content #"\r\n"))))
(define page
  (string-append "<html><head><style>p{color:red}</style><script>alert('run')</script></head><body><p>Please <b>read</b> the <a href=\"https://example.com/a\">report</a>.</p>"
                 "<img src=\"https://track.example.com/pixel.png\"><img src=\"cid:1\"><iframe src=\"https://example.com/frame\">framed</iframe>"
                 "<a href=\"javascript:alert(1)\">one</a> <a href=\"file:///etc/passwd\">two</a> <a href=\"data:text/html,x\">three</a></body></html>"))
(define letter
  (apply mail-lines
         `("From: Ann Example <ann@example.com>" "To: Bo <bo@example.com>" "Reply-To: other@example.net" "Subject: The =?utf-8?Q?caf=C3=A9?=" "Date: Thu, 24 Dec 2026 21:43:31 +0100"
           "Content-Type: multipart/mixed; boundary=b" "" "--b" "Content-Type: text/html; charset=utf-8" "" ,page
           ,@(attached "../../Prices.csv" "text/csv" #"Name,Price\nTea,3.50\n")
           ,@(attached "setup.exe" "application/octet-stream" #"MZ\0\1")
           ,@(attached "Notes.txt" "text/plain" #"some notes")
           ,@(attached "run.command" "text/plain" #"echo hello")
           "--b" "Content-Type: message/rfc822" "" "From: c@example.com" "Subject: Inside" "" "deep words" "--b--")))
(define (place-of view words) (caar (regexp-match-positions (regexp-quote words) (text-in view))))
;; As a click with Command does: it puts the caret there first.
(define (follow! view words)
  (define place (add1 (place-of view words)))
  (update-view! view #:selection (selection-cursor place))
  (check-equal? (run! view 'open-link place) 'done words))
(define (settle!) (turns 40))

(test-case "a saved message shows who, when, its words and what is attached, and is not changed"
  (define view (opened "letter.eml" letter))
  (define shows (text-in view))
  (for ([words '("The caf\u00E9" "From: Ann Example <ann@example.com>" "Answers go to: other@example.net" "Prices.csv (" "setup.exe (" "Inside.eml (" "Please read the report." "Pictures in the message are not shown")])
    (check-true (string-contains? shows words) words))
  (for ([words '("alert" "color:red" "pixel" "../" "framed")]) (check-false (string-contains? shows words) words))
  (define properties (property-set->list (document-properties (document-record-value (view-record (current-workspace) view)))))
  (check-equal? (for/list ([p (in-list properties)] #:when (eq? (third p) 'link)) (fourth p)) '("https://example.com/a"))
  (check-false (unsaved? view))
  (check-exn #rx"not changed" (lambda () (run! view 'edit-text (list (list 0 0 "x")))))
  (check-equal? (text-in view) shows)
  (check-equal? (file->string (file "letter.eml")) letter)
  (close-all!))

(test-case "an attachment opens in a tab of its own with its name, by its own kind, and is in no file"
  (define view (opened "letter.eml" letter))
  (define before (sort (map path->string (directory-list folder)) string<?))
  (void (follow! view "Prices.csv"))
  (settle!)
  (define table (last (open-views)))
  (check-not-equal? table view)
  (check-equal? (document-record-kind (view-record (current-workspace) table)) 'csv)
  (check-equal? (cell-text (computed table 'csv-sheet) 1 0) "Tea")
  (check-equal? (signal-peek (file-title table)) "Prices.csv")
  (check-false (signal-peek (document-path (file-of table))))
  (check-false (unsaved? table))
  (void (follow! view "Inside.eml"))
  (settle!)
  (check-regexp-match #rx"deep words" (text-in (last (open-views))))
  (void (follow! view "Notes.txt"))
  (settle!)
  (check-equal? (text-in (last (open-views))) "some notes")
  (check-equal? (sort (map path->string (directory-list folder)) string<?) before)
  ;; one that is saved is an ordinary file, with that file's name
  (choosing (file "kept.csv") (document-save-as! (file-of table)))
  (check-equal? (file->bytes (file "kept.csv")) #"Name,Price\nTea,3.50\n")
  (check-equal? (signal-peek (file-title table)) "kept.csv")
  (close-all!))

(test-case "a program that is attached is not opened, by Rackmac or by the system"
  (define view (opened "letter.eml" letter))
  (define-values (open asked-before) (values (length (open-views)) (length (test-files-calls system))))
  (void (follow! view "setup.exe"))
  (settle!)
  (check-equal? (length (open-views)) open)
  ;; one that is words is shown as text, once the person has said so
  (answering "Cancel" (void (follow! view "run.command")) (settle!))
  (check-regexp-match #rx"is a program.*as text" (first asked))
  (check-equal? (length (open-views)) open)
  (answering "Open as Text" (void (follow! view "run.command")) (settle!))
  (check-equal? (text-in (last (open-views))) "echo hello")
  (check-true (for/or ([m (in-list (messages))]) (regexp-match? #rx"setup.exe.*was not opened" m)))
  (check-equal? (length (test-files-calls system)) asked-before)
  (close-all!))

(test-case "all attachments are saved in one folder, over nothing that is there"
  (define at (build-path folder "saved"))
  (make-directory at)
  (call-with-output-file (build-path at "Prices.csv") (lambda (out) (write-string "mine" out)))
  (define view (opened "letter.eml" letter))
  (choosing at (run! view 'save-attachments) (settle!))
  ;; one that is still being written has another name until it is whole
  (until "the files" (lambda () (equal? (sort (map path->string (directory-list at)) string<?) '("Inside.eml" "Notes.txt" "Prices 2.csv" "Prices.csv" "run.command" "setup.exe"))))
  (check-equal? (file->string (build-path at "Prices.csv")) "mine")
  (check-equal? (file->bytes (build-path at "Prices 2.csv")) #"Name,Price\nTea,3.50\n")
  (check-equal? (file->bytes (build-path at "setup.exe")) #"MZ\0\1")
  (close-all!))

(test-case "a message saved by Outlook reads as any other, and one inside it opens"
  (define bytes
    (message-file (list '(#x0037 "Plans") '(#x0042 "Ann") '(#x0065 "ann@example.com") '(#x3FDE (number . 65001)) '(#x1013 #"<p>Please <b>read</b></p><img src=\"https://track.example.com/a.png\">"))
                  (person-of 0 1 "Bo" "bo@example.com") (attached-file 0 "Prices.csv" #"Name,Price\nTea,3.50\n") (attached-message 1 '((#x0037 "Earlier") (#x1000 "deep words")))))
  (define view (opened "Plans.msg" bytes))
  (for ([words '("Plans" "From: Ann <ann@example.com>" "To: Bo <bo@example.com>" "Prices.csv (" "Earlier.msg (" "Please read" "Pictures in the message are not shown")])
    (check-true (string-contains? (text-in view) words) words))
  (follow! view "Earlier.msg")
  (settle!)
  (check-regexp-match #rx"deep words" (text-in (last (open-views))))
  (follow! view "Prices.csv")
  (settle!)
  (check-equal? (cell-text (computed (last (open-views)) 'csv-sheet) 1 0) "Tea")
  (check-equal? (file->bytes (file "Plans.msg")) bytes)
  (close-all!))

(test-case "a .doc file is shown to be read, is never written in another format, and a copy of it can be changed"
  (define bytes (file->bytes old-word-file))
  (define view (opened "Old plan.doc" bytes))
  (define shows (text-in view))
  (check-true (string-contains? shows "First note"))
  (check-false (string-contains? shows "HYPERLINK"))
  (check-exn #rx"can be read here, and not changed" (lambda () (run! view 'edit-text (list (list 0 1 "X")))))
  (check-equal? (text-in view) shows)
  (with-handlers ([exn:fail? void]) (run! view 'save))
  (settle!)
  (check-equal? (file->bytes (file "Old plan.doc")) bytes)
  (check-equal? (run! view 'edit-doc-copy) 'done)
  (settle!)
  (define copy (last (open-views)))
  (check-equal? (text-in copy) shows)
  (check-equal? (run! copy 'edit-text (list (list 0 1 "X"))) 'done)
  (check-equal? (string-ref (text-in copy) 0) #\X)
  (check-equal? (file->bytes (file "Old plan.doc")) bytes)
  (close-all!))

;; One of them is 143.9 pixels wide.
(test-case "the pictures of a .doc file show, also where their size is no whole number of pixels"
  (define view (opened "Pages.doc" (file->bytes old-pages-file)))
  (define all (map decoration-spec (decoration-set->list (computed view 'wordprocessor-pictures))))
  (check-equal? (length all) 3)      ; and a text box
  (for ([its (in-list all)]) (check-true (inline-image? (if (shown-as? its) (shown-as-content its) its)) (format "~a" its)))
  (close-all!))

(test-case "a page that is too long for its formatting shows its words, and nothing of its scripts"
  (define view
    (opened "long.eml" (string-append "From: a@example.com\r\nContent-Type: text/html\r\n\r\n<style>p{color:red}</style><script>if (1 < 2) alert('run')</script>"
                                      (string-append* (for/list ([i (in-range 21000)]) (format "<p><b>word</b> &amp; ~a</p>" i))))))
  (define shows (text-in view))
  (check-true (and (string-contains? shows "too long to show with its formatting") (string-contains? shows "word & 20999")))
  (for ([words '("alert" "color" "<p>")]) (check-false (string-contains? shows words) words))
  (close-all!))

(test-case "a message that is too large says so"
  (check-regexp-match #rx"100.0 MB" (read-mail-document (make-bytes 100000001 32))))

(test-case "names that somebody else chose"
  (check-equal? (map good-name '("../../a.pdf" "C:\\x\\b.doc" "a\u202Efdp.exe" ".hidden" "con.txt" "a:b?.txt" "x. ." "" "/" "..")) '("a.pdf" "b.doc" "afdp.exe" "hidden" "_con.txt" "a_b_.txt" "x" #f #f #f))
  (define long (good-name (string-append (make-string 400 #\u00E9) ".docx")))
  (check-true (and (string-suffix? long ".docx") (< (bytes-length (string->bytes/utf-8 long)) 255))))

(test-case "nothing failed in the background"
  (check-equal? (failures) failures-before))

;; What the opened picture draws, by the colour at a pixel of the picture.
(define (drawn bytes)
  (define view (opened "drawn.png" bytes))
  (define picture (second (computed view 'picture-shown)))
  (define el (shown picture-view?))
  (frame!)
  (define b (element-absolute-bounds el))
  (define frame (native-window-frame shell))
  (define-values (across _high pixels) (picture-pixels ((drawing-backend-read-frame (frame-backend frame)) frame)))
  (define k (/ across (root-width (window-root shell))))
  (define zoom (fit-zoom (shown-picture-width picture) (shown-picture-height picture) (rect-w b) (rect-h b) (and (shown-picture-drawing picture) #t)))
  (define x0 (+ (rect-x b) (start-of (/ (shown-picture-width picture) 2) (shown-picture-width picture) zoom (rect-w b))))
  (define y0 (+ (rect-y b) (start-of (/ (shown-picture-height picture) 2) (shown-picture-height picture) zoom (rect-h b))))
  (values view zoom x0 y0 across k pixels))
(test-case "a large picture is drawn whole, in the middle"
  (define-values (view zoom x0 y0 across k pixels) (drawn wide))
  (define (at x y) (colour-at across k pixels (+ x0 (* zoom x)) (+ y0 (* zoom y))))
  (check-true (near? (at 160 200) '(255 0 0)))
  (check-true (near? (at 1440 200) '(0 0 255)))
  (check-false (near? (colour-at across k pixels (+ x0 (* zoom 160)) (- y0 20)) '(255 0 0)))
  (check-false (near? (colour-at across k pixels (+ x0 (* zoom 160)) (+ y0 (* zoom 400) 20)) '(255 0 0)))
  (close-all!))

(test-case "what can be seen through is white"
  (define-values (view zoom x0 y0 across k pixels) (drawn (write-picture (render-picture 100 100 (lambda (g) (fill-rect! g "#ff0000" 0 0 50 100))))))
  (define (at x y) (colour-at across k pixels (+ x0 (* zoom x)) (+ y0 (* zoom y))))
  (check-true (near? (at 20 50) '(255 0 0)))
  (check-true (near? (at 80 50) '(255 255 255)))
  (close-all!))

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
  (define-values (view zoom x0 y0 across k pixels) (drawn (turned jpeg 6)))
  (define (at x y) (colour-at across k pixels (+ x0 (* zoom x)) (+ y0 (* zoom y))))
  (check-true (near? (at 40 30) '(255 0 0)))
  (check-true (near? (at 40 130) '(0 0 255)))
  (close-all!))
