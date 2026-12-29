#lang racket/base
;; The assistant in .xlsx files (rackmac #969, docs/ASSISTANT.md): it reads the cells by name and changes them in the open workbook, one request is one step of Undo, and
;; what the person did in other cells meanwhile stays. The model is a stand-in.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/rally/main.rkt" document-save!)
         (only-in "../../rackmac-sheets/main.rkt" cell-text open-workbook read-sheets sheet-name workbook-cells-between workbook-changed workbook-moved) (only-in "../../rackmac-sheets/tests/build.rkt" workbook-of)
         "../../rackmac-kernel/main.rkt" "../../rackmac-llm/main.rkt" "../assistant.rkt" "../files.rkt" "../settings.rkt" "../workspace.rkt")

(define heard '())
(define script '())
(ask-with! (lambda (_m turns #:system _system #:tools _tools #:on-text on-text #:on-call on-call)
             (set! heard turns)
             (define r (if (null? script) (reply "Done." '() 'end (hasheq)) (begin0 (first script) (set! script (rest script)))))
             (on-text (reply-text r))
             (for ([c (in-list (reply-calls r))]) (on-call c))
             r))
(define (call name . fields) (tool-call (symbol->string (gensym "c")) name (apply hasheq fields)))
(define (given-back) (results-all (last heard)))
(define (ask! . then) (set! script then) (send! "Do it") (until "the answer" (lambda () (not (hash-ref (assistant-now) 'busy?)))) (turns))
(define (calls . all) (reply "" all 'tools (hasheq)))
(define (cells-of number sheet . pairs)
  (define its (let loop ([p pairs]) (if (null? p) '() (cons (hasheq 'cell (first p) 'content (second p)) (loop (cddr p))))))
  (if sheet (call "change_cells" 'document number 'sheet sheet 'cells its) (call "change_cells" 'document number 'cells its)))

(start-shell!)
(set-setting! 'assistant.service 'openai)
(set-setting! 'assistant.model "a-model")

(define (words place s) (format "<c r=\"~a\" t=\"inlineStr\"><is><t>~a</t></is></c>" place s))
(define styles
  (string-append "<fonts count=\"1\"><font><sz val=\"11\"/></font></fonts><fills count=\"1\"><fill><patternFill patternType=\"none\"/></fill></fills>"
                 "<cellXfs count=\"2\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\"/><xf numFmtId=\"10\" fontId=\"0\" fillId=\"0\" applyNumberFormat=\"1\"/></cellXfs>"))
(define goods
  (string-append "<sheetData><row r=\"1\">" (words "A1" "Tea") "<c r=\"B1\"><v>10</v></c></row><row r=\"2\">" (words "A2" "007") "<c r=\"B2\"><v>5</v></c></row>"
                 "<row r=\"3\" hidden=\"1\"><c r=\"B3\" s=\"1\"><v>0.5</v></c></row><row r=\"4\"><c r=\"B4\"><f>SUM(B1:B2)</f><v>15</v></c></row></sheetData>"))
(define book (workbook-of #:styles styles (list (list "Goods" "visible" goods) (list "Other" "visible" "<sheetData/>"))))
(define (opened name bytes)
  (define view (or (open-file! (put! name bytes)) (error 'opened "~a: ~a" name (messages))))
  (run! view 'assistant-new) (turns)
  view)
(define (number-of view) (view-state-ref (view-of (current-workspace) view)))
(define (read! view) (ask! (calls (call "read_document" 'document (number-of view)))) (tool-result-text (first (given-back))))
(define (saved view name) (document-save! (file-of view)) (check-false (unsaved? view)) (first (read-sheets (open-workbook (file->bytes (file name))))))

(test-case "it reads the cells by name, with formulas, what they show and what is hidden"
  (define view (opened "goods.xlsx" book))
  (define told (read! view))
  (check-true (string-contains? told "Sheet \"Goods\"\nA1: Tea\nB1: 10\nA2: 007\nB2: 5\nB3: 50% (shows 50.00%) (hidden)\nB4: =SUM(B1:B2) (shows 15)\n\nSheet \"Other\", empty") told)
  (check-false (string-contains? told "not changed"))
  (close-all!))

(test-case "it changes cells in the open file; a request is one step of Undo, and Redo"
  (define view (opened "goods.xlsx" book))
  (define n (number-of view))
  (ask! (calls (cells-of n "Goods" "A1" "Green tea" "B1" "20") (cells-of n "Goods" "B5" "=B4*2") (cells-of n "Other" "A1" "Note")))
  (check-equal? (map tool-result-error? (given-back)) '(#f #f #f) (format "~a" (given-back)))
  (check-true (string-contains? (read! view) "A1: Green tea\nB1: 20\nA2: 007\nB2: 5\nB3: 50% (shows 50.00%) (hidden)\nB4: =SUM(B1:B2) (shows 25)\nB5: =B4*2 (shows 50)\n\nSheet \"Other\"\nA1: Note"))
  (define s (saved view "goods.xlsx"))
  (check-equal? (cell-text s 0 0) "Green tea")
  (run! view 'undo) (turns)
  (check-true (string-contains? (read! view) "A1: Tea\nB1: 10\nA2: 007\nB2: 5\nB3: 50% (shows 50.00%) (hidden)\nB4: =SUM(B1:B2) (shows 15)\n\nSheet \"Other\", empty"))
  (run! view 'redo) (turns)
  (check-true (string-contains? (read! view) "B5: =B4*2 (shows 50)"))
  (close-all!))

(test-case "what cannot be done is said"
  (define view (opened "goods.xlsx" book))
  (define n (number-of view))
  (define (told . its) (ask! (calls (apply cells-of n its))) (check-true (tool-result-error? (first (given-back)))) (tool-result-text (first (given-back))))
  (define before (read! view))
  (check-regexp-match #rx"\"Goods\", \"Other\"" (told #f "A1" "x"))
  (check-regexp-match #rx"no such sheet" (told "Bads" "A1" "x"))
  (check-regexp-match #rx"no cell" (told "Goods" "AAAA1" "x"))
  (check-regexp-match #rx"more than once" (told "Goods" "A1" "x" "a1" "y"))
  (ask! (calls (call "change_document" 'document n 'changes (list (hasheq 'old_text "Tea" 'new_text "x")))))
  (check-regexp-match #rx"change_cells" (tool-result-text (first (given-back))))
  (check-equal? (read! view) before)
  (define note (opened "a.txt" "Tea"))
  (ask! (calls (cells-of (number-of note) #f "A1" "x")))
  (check-regexp-match #rx"no spreadsheet" (tool-result-text (first (given-back))))
  (close-all!))

(test-case "a change is taken back past what was done in other cells, and not past one of the same cell"
  (define w0 (open-workbook book))
  (define (typed w name . cells) (workbook-changed w name (list 'cells cells)))
  (define its (typed w0 "Goods" '(0 1 "20") '(3 1 "")))
  (define mine (typed its "Goods" '(0 0 "Milk")))
  (define back (workbook-moved its w0 mine))
  (check-equal? (cell-text (first (read-sheets back)) 0 0) "Milk")
  (check-equal? (cell-text (first (read-sheets back)) 0 1) "10")
  (check-equal? (cell-text (first (read-sheets back)) 2 1) "15" "the formula too")
  (check-equal? (workbook-cells-between w0 mine) '(("Goods" 0 1) ("Goods" 3 1) ("Goods" 0 0)))
  (check-false (workbook-moved its w0 (typed its "Goods" '(0 1 "30"))))
  (check-false (workbook-moved its w0 (workbook-changed its "Goods" '(insert-rows 0 1))) "cells that move")
  (define number (typed w0 "Goods" '(1 0 "8")))
  (check-equal? (cell-text (first (read-sheets (workbook-moved number w0 (typed number "Goods" '(0 0 "Milk"))))) 1 0) "007")
  (define codes (open-workbook (workbook-of #:styles styles (list (list "Goods" "visible" (string-append "<sheetData><row r=\"1\">" (words "A1" "12") "</row></sheetData>"))))))
  (define changed (typed codes "Goods" '(0 0 "x")))
  (check-false (workbook-moved changed codes (typed changed "Goods" '(1 0 "y"))) "typed, it would be the number 12 and no longer a text"))
