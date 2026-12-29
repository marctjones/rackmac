#lang racket/base
;; What the blocks of code in a note that show as something else ask for: a chart, a view or a diagram. From the text alone, without a window.
;; The Markdown part shows them (rackmac-parts/markdown), and an export draws them (note-drawings.rkt).
;;
;; A chart (rackmac #750) is a block of code that is called chart, drawn from the table above it, so it changes as the table does.
;;
;;   ```chart
;;   kind: column
;;   title: Sales by month
;;   ```
;;
;; kind: column, bar, line, pie or scatter; column when it does not say. stacked: yes puts the series on top of each other. columns: the names of those to
;; show, with commas; all when it does not say. The first column that is shown has the words along the axis, or the x values of a scatter chart, and each
;; other one that has numbers is a series. The chart is worked out from the text alone, with the note's look; what cannot be drawn says why in its place.
(require racket/contract/base racket/list racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/flowchart.rkt" "../rackmac-markdown/tables.rkt" (only-in "../rackmac-markdown/headings.rkt" inlines->text)
         "late.rkt")
(require-late "note-charts.rkt" chart-made)
(require-late "../rackmac-sheets/chart.rkt" chart?)
(provide (contract-out
          [closed-block-of? (-> md:block? string? boolean?)]    ; a block of code that is called this, with its last line
          [chart-block? (-> any/c boolean?)]                    ; a block of a note that shows as a chart. One without its last line does not yet
          [chart-of (-> string? (listof md:block?) md:block? (or/c chart? string?))]     ; the note's text and blocks, and the chart's; or why there is none, for the person
          [chart-settings (-> string? md:block? (listof (cons/c string? string?)))]
          [chart-kind-names (listof string?)]
          [view-block? (-> any/c boolean?)]
          [view-words (-> string? md:block? string?)]            ; the note's text and the block: what it asks, on one line
          [diagram-of (-> string? md:block? (or/c #f flowchart?))]))     ; the note's text and one of its blocks. #f also for one that is not all understood

(define chart-kind-names '("column" "bar" "line" "pie" "scatter"))
(define (chart-block? b) (and (md:block? b) (closed-block-of? b "chart")))
(define (closed-block-of? b name)
  (and (md:code-block? b) (md:code-block-fenced? b)
       (equal? name (string-downcase (first (string-split (string-append (or (md:code-block-info b) "") " -")))))
       (= 2 (count (lambda (t) (eq? (md:token-role t) 'fence)) (md:block-tokens b)))))

;; ---- charts ------------------------------------------------------------------------------------------

(define setting-line #px"^\\s*([A-Za-z]+)\\s*:\\s*(.*?)\\s*$")
(define (line-text text l)       ; l: (list from to spaces-before)
  (substring text (car l) (cadr l)))
(define (chart-settings text b)
  (for*/list ([l (in-list (md:code-block-lines b))]
              [m (in-value (regexp-match setting-line (line-text text l)))] #:when m)
    (cons (string-downcase (second m)) (third m))))
(define (chart-of text blocks b) (chart-made blocks b (chart-settings text b) chart-kind-names))

;; ---- views and diagrams ------------------------------------------------------------------------------

(define (view-block? b) (and (md:block? b) (closed-block-of? b "view")))
(define (view-words text b) (string-normalize-spaces (string-join (for/list ([l (in-list (md:code-block-lines b))]) (substring text (first l) (second l))) " ")))

(define (diagram-of text b)
  (and (closed-block-of? b "mermaid")
       (read-flowchart (string-join (for/list ([l (in-list (md:code-block-lines b))]) (substring text (first l) (second l))) "\n"))))
