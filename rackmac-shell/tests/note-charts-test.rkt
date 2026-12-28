#lang racket/base
;; Charts in a note, drawn from the table above them (rackmac-shell/note-blocks.rkt and rackmac-parts/markdown, rackmac #750).
(require "isolated.rkt" "support.rkt" "note-looks.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/main.rkt" focus! window-content)
         (only-in "../../rally/rally/editor.rkt" selection-cursor text-view?)
         (only-in "../../rally/rally/element.rkt" element-descendants property)
         (only-in "../../rally/rally/test.rkt" window-run-frame!)
         "../../rackmac-kernel/main.rkt" (prefix-in md: "../../rackmac-markdown/main.rkt") "../../rackmac-sheets/chart.rkt"
         "../files.rkt" "../note-blocks.rkt" "../markdown-table-commands.rkt" "../window.rkt" "../workspace.rkt")

(define sales "| Month | North | South | Note |\n|---|--:|--:|---|\n| Jan | 1,200 | 90% | a |\n| **Feb** | (3) | | b |\n")
(define (drawn . lines)
  (define text (string-append sales "\n```chart\n" (string-append* (map (lambda (l) (string-append l "\n")) lines)) "```\n"))
  (define blocks (md:document-children (md:parse-document text #:extensions md:all-extensions)))
  (chart-of text blocks (findf chart-block? blocks)))
(define (its-group c) (first (chart-groups c)))
(define (names c) (map series-name (group-series (its-group c))))

(test-case "the columns with numbers are the series, and the first column has the words along the axis"
  (define c (drawn "kind: line" "Title: Sales "))
  (check-equal? (chart-title c) "Sales")
  (check-equal? (group-kind (its-group c)) 'line)
  (check-equal? (chart-categories c) (vector "Jan" "Feb"))
  (check-equal? (names c) '("North" "South"))
  (check-equal? (map series-values (group-series (its-group c))) (list (vector 1200 -3) (vector 9/10 #f)))
  (check-equal? (group-kind (its-group (drawn))) 'bar))

(test-case "columns, stacked and bar say which and how; a pie has one series"
  (check-equal? (names (drawn "columns: month, south")) '("South"))
  (define c (its-group (drawn "kind: Bar" "stacked: yes")))
  (check-equal? (list (group-stacked c) (group-sideways? c)) '(sum #t))
  (check-equal? (names (drawn "kind: pie")) '("North")))

(test-case "what cannot be drawn says why"
  (check-regexp-match "no kind of chart named \u201Cradar\u201D" (drawn "kind: radar"))
  (check-regexp-match "no column named \u201CEast\u201D" (drawn "columns: Month, East"))
  (check-regexp-match "no numbers" (drawn "columns: Month, Note"))
  (check-regexp-match "needs numbers in the first column" (drawn "kind: scatter"))
  (define alone "```chart\n```\n")
  (define blocks (md:document-children (md:parse-document alone #:extensions md:all-extensions)))
  (check-regexp-match "there is none" (chart-of alone blocks (first blocks)))
  (check-false (chart-block? (first (md:document-children (md:parse-document "```chart\nkind: bar\n" #:extensions md:all-extensions))))))

(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell) (turns))
(define (charts) (part-elements (window-content shell) 'chart-in-text))
(define (kind-shown) (and (= 1 (length (charts))) (let ([c (property (first (charts)) 'chart)]) (and (chart? c) c))))
(define (kind-named name) (findf (lambda (k) (string=? (chart-kind-name k) name)) chart-kinds))

(test-case "Chart puts one below the table, changes its kind, gives it a title, and follows the table"
  (define view (open-file! (put! "Sales.md" (string-append sales "\nAfter.\n"))))
  (frame!) (focus! (findf text-view? (element-descendants (window-content shell)))) (frame!)
  (update-view! view #:selection (selection-cursor 3)) (frame!)
  (check-equal? (run! view 'insert-chart (kind-named "column")) 'done)
  (check-equal? (text-in view) (string-append sales "\n```chart\nkind: column\n```\n\nAfter.\n"))
  (until "the chart" (lambda () (frame!) (kind-shown)))
  (check-equal? (run! view 'insert-chart (kind-named "line")) 'done)
  (check-equal? (run! view 'chart-title "Two  towns") 'done)
  (check-equal? (text-in view) (string-append sales "\n```chart\ntitle: Two towns\nkind: line\n```\n\nAfter.\n"))
  (until "its title" (lambda () (frame!) (let ([c (kind-shown)]) (and c (equal? (chart-title c) "Two towns") (eq? 'line (group-kind (its-group c)))))))
  (define at (caar (regexp-match-positions #rx"1,200" (text-in view))))
  (check-equal? (run! view 'edit-text (list (list at (+ at 5) "7"))) 'done)
  (until "the new number" (lambda () (frame!) (let ([c (kind-shown)]) (and c (equal? 7 (vector-ref (series-values (first (group-series (its-group c)))) 0))))))
  (close-all!))

(test-case "without a table there is nothing to draw a chart of"
  (define view (open-file! (put! "Words.md" "Only words.\n")))
  (frame!)
  (check-not-equal? (with-handlers ([exn:fail? (lambda (_) 'refused)]) (run! view 'insert-chart (kind-named "pie"))) 'done)
  (check-equal? (text-in view) "Only words.\n")
  (close-all!))
