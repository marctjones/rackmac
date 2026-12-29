#lang racket/base
;; Search Open Tabs in files that show in a way of their own, tables and slides, and in documents: what is found, and going there. The window is not on the
;; screen, and the files are made here.
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/main.rkt" window-content window-root)
         (only-in "../../rally/rally/grid.rkt" grid-view-active-cell grid-view?)
         (only-in "../../rally/rally/editor.rkt" sel-range-from sel-range-to selection-main)
         (only-in "../../rally/rally/element.rkt" element-ancestors element-descendants element-visible?)
         (only-in "../../rally/rally/test.rkt" find-all root-focused window-run-frame!)
         (only-in "../../rackmac-docx/tests/build.rkt" docx-bytes) (only-in "../../rackmac-odf/tests/build.rkt" sample)
         (only-in "../../rackmac-pptx/tests/build.rkt" box deck-file shape sheet) (only-in "../../rackmac-sheets/tests/build.rkt" workbook-of)
         "../../rackmac-kernel/main.rkt" (except-in "../entries.rkt" panel) "../files.rkt" "../panel.rkt" "../workspace.rkt" (only-in "../window.rkt" open-shell!))

(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell))
(define (opened name bytes) (or (open-file! (put! name bytes)) (error 'opened "~a was not opened: ~a" name (messages))))
(define (says? rx) (frame!) (pair? (find-all shell #:name rx)))
(define (shown? el) (and (element-visible? el) (andmap element-visible? (element-ancestors el))))
(define (chosen-cell) (frame!) (for/last ([e (in-list (element-descendants (window-content shell)))] #:when (and (grid-view? e) (shown? e))) (grid-view-active-cell e)))

(define (rows) ((panel-content (panel-named 'note-search)) (make-context (current-workspace) #:source 'menu)))
(define (words-of rows) (append-map (lambda (r) (append (panel-item-cells r) (words-of (panel-item-children r)))) rows))
;; Searches until the first row says this, since a file may still be read, and gives all that is listed.
(define (search typed said)
  (until said (lambda ()
                (define before (rows))       ; the search starts at the next turn
                (check-equal? (run! (active-view (current-workspace)) 'search-open-tabs typed) 'done)
                (until "an answer" (lambda () (not (or (eq? (rows) before) (equal? (words-of (rows)) '("Looking\u2026"))))))
                (let ([w (words-of (rows))]) (and (equal? (first w) said) (not (regexp-match? #rx"not read yet" (last w))) (rest w))))))
(define (go-to! line)
  (define r (let look ([rows (rows)]) (for/or ([r (in-list rows)]) (if (equal? (panel-item-cells r) (list line)) r (look (panel-item-children r))))))
  (define value (panel-item-value (or r (error 'go-to! "no row ~s" line))))
  (define command (if (regexp-match? #rx"^(Slide|[A-Z][a-z]* ?[A-Z]+[0-9]+|[A-Z]+[0-9]+)" line) 'open-tab-place 'open-note-place))
  (check-equal? (run! #f command #:subject (chosen-subject (list (presented value (address 'workspace '(note-search)) 0 #f)))) 'done)
  (frame!))

(define (cell place s) (format "<c r=\"~a\" t=\"inlineStr\"><is><t>~a</t></is></c>" place s))
(define (rows-xml . rows) (string-append "<sheetData>" (string-append* (for/list ([r (in-list rows)]) (format "<row r=\"~a\"~a>~a</row>" (first r) (second r) (third r)))) "</sheetData>"))
(define book
  (workbook-of (list (list "Goods" "visible" (rows-xml (list 1 "" (string-append (cell "A1" "Name") (cell "B1" "Place"))) (list 2 " hidden=\"1\"" (cell "A2" "Secret")) (list 3 "" (string-append (cell "A3" "Tea") (cell "B3" "Harbour street")))))
                     (list "Plans" "visible" (rows-xml (list 4 "" (cell "C4" "A new harbour")))))))
(define (sld . texts) (sheet "sld" (shape #:look (box 100 100 300 200) #:body (string-append "<a:bodyPr/>" (string-append* (for/list ([t (in-list texts)]) (format "<a:p><a:r><a:t>~a</a:t></a:r></a:p>" t)))))))
(define deck (deck-file (list (sld "Welcome") (sld "Costs" "The harbour is dear"))))
(define memo (docx-bytes "<w:p><w:r><w:t>To all staff</w:t></w:r></w:p><w:p><w:r><w:t>The harbour closes</w:t></w:r></w:p>"))

(test-case "a workbook: each cell with the words, in every sheet, and a click goes to it"
  (define view (opened "goods.xlsx" book))
  (check-equal? (search "harbour" "1 open file has harbour") '("goods.xlsx" "Goods B3: Harbour street" "Plans C4: A new harbour"))
  (define other (new-file!))
  (go-to! "Plans C4: A new harbour")
  (check-equal? (active-view (current-workspace)) view)
  (until "the second sheet's cell" (lambda () (equal? (chosen-cell) '(3 . 2))))
  (check-pred grid-view? (root-focused (window-root shell)))
  (go-to! "Goods B3: Harbour street")
  (until "the first sheet's cell, in the second row that shows" (lambda () (equal? (chosen-cell) '(1 . 1))))
  (check-pred grid-view? (root-focused (window-root shell)))
  (check-equal? (search "harbour tea" "1 open file has harbour + tea") '("goods.xlsx" "Goods A3: Tea" "Goods B3: Harbour street" "Plans C4: A new harbour"))
  (define place (chosen-subject (list (presented (panel-item-value (first (panel-item-children (second (rows))))) (address 'workspace '(note-search)) 0 #f))))
  (check-equal? (search "harbour coffee" "No open file has harbour + coffee") '())
  (close-all!)
  (check-exn #rx"was closed" (lambda () (run! #f 'open-tab-place #:subject place))))

(test-case "a CSV file is searched as the table that it shows as, with what was typed, and as a text once it shows as one"
  (define view (opened "prices.csv" #"Name,Price\nTea,3.50\nCup,harbour\n"))
  (check-equal? (search "harbour" "1 open file has harbour") '("prices.csv" "B3: harbour"))
  (go-to! "B3: harbour")
  (until "the cell" (lambda () (equal? (chosen-cell) '(2 . 1))))
  (check-equal? (run! view 'show-as-text) 'done)
  (frame!)
  (check-equal? (search "harbour" "1 open file has harbour") '("prices.csv" "Cup,harbour"))
  (close-all!))

(test-case "a presentation: the slides with the words, and a click shows the slide"
  (define view (opened "talk.pptx" deck))
  (check-equal? (search "harbour" "1 open file has harbour") '("talk.pptx" "Slide 2: The harbour is dear"))
  (check-true (says? #rx"^Slide 1 of 2$"))
  (go-to! "Slide 2: The harbour is dear")
  (until "the slide" (lambda () (says? #rx"^Slide 2 of 2$")))
  (close-all!)
  ;; one that was never drawn goes there once it is
  (define behind (opened "talk 2.pptx" deck))
  (define front (new-file!))
  (check-equal? (search "harbour" "1 open file has harbour") '("talk 2.pptx" "Slide 2: The harbour is dear"))
  (check-equal? (active-view (current-workspace)) front)
  (go-to! "Slide 2: The harbour is dear")
  (until "the slide" (lambda () (says? #rx"^Slide 2 of 2$")))
  (check-equal? (active-view (current-workspace)) behind)
  (close-all!))

(test-case "a document, and a spreadsheet of another program, beside each other"
  (define doc (opened "memo.docx" memo))
  (define ods (opened "budget.ods" (sample "budget.ods")))
  (check-equal? (search "harbour" "1 open file has harbour") '("memo.docx" "The harbour closes"))
  (go-to! "The harbour closes")
  (define range (selection-main (view-state-selection (view-of (current-workspace) doc))))
  (check-equal? (active-view (current-workspace)) doc)
  (check-equal? (substring (text-in doc) (sel-range-from range) (sel-range-to range)) "harbour")
  (check-equal? (take (search "\"text 1\"" "1 open file has text 1") 2) '("budget.ods" "Second sheet B1: text 1"))
  (close-all!))

(test-case "nothing went wrong unseen" (check-equal? (for/list ([r (in-list (recent-reports 100))] #:unless (eq? (report-level r) (quote slow))) (report-message r)) (list)))
