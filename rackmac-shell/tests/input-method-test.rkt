#lang racket/base
;; Input methods, as for Japanese, and dead keys: what is composed shows in place and is no part of the document until it is committed, beside marks that
;; are hidden, in a list and in a cell, and while the look of the document is worked out again (#967). As a system's input method sends it to the window.
(require "isolated.rkt" (except-in "support.rkt" type!) rackunit racket/list racket/string
         (only-in "../../rally/rally/element.rkt" element-ancestors element-descendants element-visible? shortcut-mod)
         (only-in "../../rally/rally/grid.rkt" grid-view? grid-view-draft grid-view-select!)
         (only-in "../../rally/rally/editor.rkt" selection-cursor)
         (only-in "../../rally/rally/main.rkt" focus! window-content window-root)
         (only-in "../../rackmac-sheets/main.rkt" cell-text read-sheets) (only-in "../../rackmac-sheets/tests/build.rkt" workbook-of)
         (only-in "../../rackmac-kernel/private/part-kind.rkt" kind-value-data)
         (only-in "../../rally/rally/test.rkt" press! root-text-input! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../../rackmac-docx/tests/build.rkt" "../files.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell))
(define (settled!) (for ([_ 20]) (sleep 0.02) (frame!)))      ; what is worked out in the background arrives
(define (send! type words [start (string-length words)]) (root-text-input! (window-root shell) type words #:start start #:length 0) (frame!))
(define (after view words) (cdar (regexp-match-positions (regexp-quote words) (text-in view))))
(define (caret! view at) (update-view! view #:selection (selection-cursor at)) (settled!))
;; Composes in steps, with time for the look between them, and commits.
(define (composes! view at steps commit)
  (define before (text-in view))
  (caret! view at)
  (for ([s (in-list steps)])
    (send! 'compose s)
    (settled!)
    (check-equal? (text-in view) before "nothing is in the document yet"))
  (send! 'commit commit)
  (settled!)
  (check-equal? (text-in view) (string-append (substring before 0 at) commit (substring before at)))
  (press! shell (list (shortcut-mod) #\z))
  (settled!)
  (check-equal? (text-in view) before "one step of Undo"))

(test-case "in a note, beside hidden marks, in a heading, a task and a table"
  (define view (open-file! (put! "ime.md" "# Title\n\nSome **bold** words and a [link](a.md).\n\n- [ ] task\n\n| A | B |\n|---|---|\n| one | two |\n")))
  (settled!)
  (for ([words '("Title" "**bold" "**bold**" "[link" "task" "one")])
    (composes! view (after view words) '("に" "にほ" "にほん") "日本"))
  (close-all!))

(test-case "a dead key and its letter"
  (define view (open-file! (put! "dead.md" "caf\n")))
  (composes! view 3 '("´") "é")
  (close-all!))

(test-case "in a Word document, in a paragraph and in a numbered one"
  (define (p s) (string-append "<w:p><w:r><w:t>" s "</w:t></w:r></w:p>"))
  (define view (open-file! (put! "ime.docx" (docx-bytes (string-append (p "First") (p "Second") (p "Third"))))))
  (settled!)
  (caret! view (after view "Second"))
  (check-equal? (run! view 'wordprocessor-numbering) 'done)
  (settled!)
  (for ([words '("First" "Second")]) (composes! view (after view words) '("に" "にほん") "日本"))
  (close-all!))

(test-case "in a sheet's cell, where composing begins to change the cell"
  (define view (open-file! (put! "ime.xlsx" (workbook-of (list (list "One" "visible" "<sheetData><row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>Tea</t></is></c></row></sheetData>"))))))
  (define grid
    (until "the table" (lambda () (frame!) (for/first ([e (in-list (element-descendants (window-content shell)))] #:when (and (grid-view? e) (element-visible? e) (andmap element-visible? (element-ancestors e)))) e))))
  (define (a1) (cell-text (first (read-sheets (kind-value-data (document-record-value (view-record (current-workspace) view))))) 0 0))
  (focus! grid) (grid-view-select! grid (list 'cell 0 0)) (settled!)
  (for ([s '("に" "にほん")]) (send! 'compose s) (settled!) (check-equal? (a1) "Tea"))
  (send! 'commit "日本") (settled!)
  (check-equal? (grid-view-draft grid) "日本")
  (check-equal? (a1) "Tea" "until the cell is left")
  (press! shell 'enter) (settled!)
  (check-equal? (a1) "日本")
  (press! shell (list (shortcut-mod) #\z)) (settled!)
  (check-equal? (a1) "Tea")
  (close-all!))
