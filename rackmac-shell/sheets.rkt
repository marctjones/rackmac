#lang racket/base
;; `(require rackmac/sheets)` in a part with (view elements): CSV and Excel files as sheets, and the grid that shows one. Nothing here reads or
;; writes a file. The grid is made here and not by the part, since it asks for every cell that it draws.
(require racket/contract/base
         (only-in "../rally/main.rkt" canvas cell-style grid-range-bottom grid-range-left grid-range-right grid-range-top grid-source grid-view
                  grid-view-active-cell grid-view-scroll-to! grid-view-selected-range grid-view-select! grid-range grid-view?)
         (only-in "../rally/editor.rkt" text-style)
         (except-in "../rackmac-sheets/main.rkt" cell-style) (only-in "../rackmac-sheets/formula.rkt" column->letters)
         (only-in "../rackmac-elements/handed.rkt" provide-handed) "../rackmac-kernel/presentation.rkt"
         (only-in "../rackmac-kernel/window.rkt" kernels-own) "chart-paint.rkt" "elsewhere.rkt")
(define index/c exact-nonnegative-integer?)
(provide
 bytes->text text->bytes sheet? sheet-name sheet-notes sheet-charts placed-chart? workbook? workbook-names
 (contract-out
  ;; Both take their time, on another processor: for a derived or start-work. A string says why it cannot be shown.
  [read-csv-sheet (-> string? (or/c string? sheet?))]
  [read-workbook-sheets (-> workbook? (or/c string? (listof sheet?)))]
  [bytes->workbook (-> bytes? (or/c string? workbook?))]      ; quick; or why it cannot be opened
  [workbook->bytes (-> workbook? bytes?)]
  [empty-workbook (-> workbook?)]
  [sheet-grid-cell (-> grid-view? (or/c #f (cons/c index/c index/c)))]
  [sheet-empty? (-> sheet? boolean?)]                         ; no cell has anything in it
  [placed-chart-missing (-> placed-chart? (or/c #f string?))] ; why it is not shown, or #f
  [placed-chart-place (-> sheet? placed-chart? string?)]      ; the cell that it begins in
  [sheet-place-name (-> sheet? index/c index/c string?)]      ; "B3", as the file counts
  [sheet-cell-content (-> sheet? index/c index/c string?)]    ; the formula, or the whole value
  [sheet-selection (-> sheet? grid-view? any/c)]              ; what is selected, as a value whose text is the cells'; #f for nothing
  ;; See search in rackmac-sheets/sheet.rkt.
  [sheet-search (->* (sheet? string? #:from (cons/c index/c exact-integer?)) (#:case? boolean? #:back? boolean?)
                     (or/c #f (cons/c index/c index/c) (vector/c index/c index/c)))]))

;; ---- reading ----------------------------------------------------------------------------------------

(define read-csv-sheet (kernels-own (lambda (text) (elsewhere 'read-csv (lambda () (csv->sheet text))))))
(define read-workbook-sheets (kernels-own (lambda (w) (elsewhere 'read-workbook (lambda () (read-sheets w))))))

(define (bytes->workbook bytes)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a workbook was not read: ~a" (exn-message e))
                               "This file cannot be read. It is damaged, or it is not an Excel file.")])
    (open-workbook bytes)))
(define workbook->bytes workbook-bytes)
(define (empty-workbook) (open-workbook (empty-workbook-bytes)))

;; ---- the grid ---------------------------------------------------------------------------------------

(define (sheet-grid s #:name name #:on-select on-select)
  (define heights (sheet-heights s))
  (define usual (sheet-height s))
  (grid-view #:source (source-of s) #:name name #:grow 1 #:empty "Nothing in it"
             #:frozen-rows (sheet-frozen-rows s)
             #:column-width (sheet-width s) #:column-widths (sheet-widths s)
             #:row-height (if (hash-empty? heights) usual (lambda (r) (hash-ref heights r usual)))
             #:on-select (lambda (_selection) (on-select))))
(define (sheet-grid-go! grid row column)
  (grid-view-select! grid (list 'cell row column))
  (grid-view-scroll-to! grid row column))
(define (sheet-grid-cell grid) (grid-view-active-cell grid))

;; On white where the chart does not say, as in Excel, in a dark window too.
(define (chart-picture p #:height height)
  (define c (placed-chart-chart p))
  (define (draw g w h _look)
    ;; what cannot be drawn is left out, and the rest of the window stays
    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a chart was not drawn: ~a" (exn-message e)))])
      (when (chart? c) (paint-chart! g c 0 0 w h #:unit pixels-a-point #:ground "#ffffff"))))
  (if height
      (canvas draw #:height (min height (placed-chart-height p)) #:name (chart-words c))
      (canvas draw #:grow 1 #:name (chart-words c))))

;; A sheet of Excel's goes on past its last cell; shown are at least so many.
(define-values (least-rows least-columns) (values 100 26))
(define (source-of s)
  (define rows (max (sheet-rows s) (min least-rows (sheet-most-rows s))))
  (define columns (max (sheet-columns s) (min least-columns (sheet-most-columns s))))
  (define plain? (not (for/or ([l (in-vector (sheet-looks s))]) (and (style-of l #f) #t))))
  (define styles (make-hash))         ; (cons look colour) -> its cell-style or #f
  (grid-source #:rows (lambda () rows) #:columns (lambda () columns)
               #:cell (lambda (r c) (cell-text s r c))
               #:column-label (lambda (c) (column->letters (column-number s c)))
               #:row-label (lambda (r) (number->string (add1 (row-number s r))))
               #:align (lambda (r c) (cell-align s (cell-at s r c)))
               #:editable? (lambda (_r _c) #f)
               #:cell-style (and (not plain?)
                                 (lambda (r c)
                                   (define found (cell-at s r c))
                                   (define l (look-at s r c found))
                                   (define-values (_text color) (if (real? (and found (cell-value found))) (cell-shown s found) (values #f #f)))
                                   (hash-ref! styles (cons l color) (lambda () (style-of l color)))))
               #:merges (and (not (eq? (sheet-merges s) no-merges))
                             (lambda (range)
                               (for/list ([m (in-list (merges-in (sheet-merges s) (grid-range-top range) (grid-range-left range) (grid-range-bottom range)
                                                                 (grid-range-right range)))])
                                 (grid-range (merge-top m) (merge-left m) (merge-bottom m) (merge-right m)))))))

;; #f for a look that is only a number format. A colour that the number asks for wins. On a fill without one the ink is black or white, since
;; the window's own may be either.
(define (style-of l number-color)
  (define fill (look-fill l))
  (define color (or number-color (look-color l) (and fill (if (light? fill) "#000000" "#ffffff"))))
  (define size (and (look-size l) (max 1/4 (min 8 (look-size l)))))
  (and (or color fill size (look-bold? l) (look-italic? l) (look-underline? l) (look-strike? l) (look-wrap? l) (not (eq? (look-vertical l) 'bottom)))
       (cell-style #:text (text-style #:color color #:weight (and (look-bold? l) 'bold) #:slant (and (look-italic? l) 'italic)
                                      #:underline (and (look-underline? l) 'line) #:strike (and (look-strike? l) 'line) #:size size)
                   #:fill fill #:wrap? (look-wrap? l) #:vertical-align (look-vertical l))))
(define (light? color)
  (define (channel i) (string->number (substring color i (+ i 2)) 16))
  (> (+ (* 299 (channel 1)) (* 587 (channel 3)) (* 114 (channel 5))) 140000))

;; ---- charts -----------------------------------------------------------------------------------------

(define (sheet-empty? s) (zero? (sheet-rows s)))
(define (placed-chart-missing p) (let ([c (placed-chart-chart p)]) (and (string? c) c)))
(define (placed-chart-place s p) (sheet-place-name s (placed-chart-row p) (placed-chart-column p)))
(define pixels-a-point 4/3)

;; ---- a cell, and what is selected -------------------------------------------------------------------

(define (sheet-place-name s r c) (string-append (column->letters (column-number s c)) (number->string (add1 (row-number s r)))))
(define (sheet-cell-content s r c) (cell-content s r c))

;; Its text is made only when somebody wants it, such as Copy.
(struct selected-cells (sheet top left bottom right)
  #:methods gen:presentable
  [(define (present-title x)
     (define (name r c) (sheet-place-name (selected-cells-sheet x) r c))
     (define-values (first last) (values (name (selected-cells-top x) (selected-cells-left x)) (name (selected-cells-bottom x) (selected-cells-right x))))
     (if (string=? first last) first (string-append first ":" last)))
   (define (present-text x)
     (range-text (selected-cells-sheet x) (selected-cells-top x) (selected-cells-left x) (selected-cells-bottom x) (selected-cells-right x)))])
(define (sheet-selection s grid)
  (define range (grid-view-selected-range grid))
  (and range (selected-cells s (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range))))

(define (sheet-search s words #:from from #:case? [case? #f] #:back? [back? #f])
  (search s words #:from from #:case? case? #:back? back? #:cells 5000))

;; (sheet-grid sheet #:name string #:on-select (lambda () any)) -> the element. (sheet-grid-go! grid row column): selects a cell and shows it.
;; (chart-picture placed-chart #:height h) -> the element that draws it, as wide as it is made; #:height #f for all the room there is.
(provide-handed sheet-grid sheet-grid-go! chart-picture)
