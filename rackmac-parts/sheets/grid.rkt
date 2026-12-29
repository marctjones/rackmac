#lang rackmac/part
;; The grid that shows a sheet: every cell it draws, the looks, the merges, and the keys for Copy, Cut and Paste.
(require rackmac/elements rackmac/editor rackmac/sheets)
(provide sheet-grid sheet-grid-go! sheet-grid-cell)

;; now: a signal of the sheet, so that the grid stays, with its place and the keyboard, when something in it changes. changes?: a signal, whether
;; something can be changed. typed!, cleared! and moved! are given places that show, sized! a column and its width once it stays, and says whether
;; that became a change; menu gives a column's actions. copied! and cut!: Copy and Cut, which know formulas and looks. Paste stays the window's, which
;; gives the clipboard's text to the table. marked: a signal of the cells to mark, as they are in the file: (cons row column) -> #t. Gives the grid, and what puts into the file now what is typed there and a column that was just made wider.
(define (sheet-grid now #:name name #:on-select on-select #:changes? changes? #:on-type typed! #:on-clear cleared! #:on-add added! #:on-move moved! #:on-width [sized! #f] #:column-menu menu
                    #:marked marked #:on-copy copied! #:on-cut cut!)
  (define first-one (signal-peek now))
  ;; A file's sizes are for text of the usual size. All that show here are as much larger as the system wants the window's text.
  (define (larger size) (* size (signal-ref text-scale)))
  (define widths (signal (hasheqv)))  ; those that the person made, by the column's number in the file: a box with each
  (define (sized c shown-width)
    (define w (/ shown-width (signal-peek text-scale)))
    (define its (box w))
    (define column (column-number (signal-peek now) c))
    (define (last-one?) (eq? (hash-ref (signal-peek widths) column #f) its))
    (define (forget!) (when (last-one?) (signal-update! widths (lambda (all) (hash-remove all column)))))
    (signal-update! widths (lambda (all) (hash-set all column its)))
    ;; while the edge is dragged there is one after the other. One that goes into the file is the sheet's own as soon as there is a sheet that has it
    (when sized!
      (define (settle!)
        (when (eq? (hash-ref settling column #f) settle!)
          (hash-remove! settling column)
          (define before (signal-peek now))
          (cond [(not (and (signal-peek changes?) (sized! column w))) (forget!)]
                [(eq? (signal-peek now) before) (letrec ([stop (signal-observe! now (lambda (_) (stop) (forget!)))]) (void))]
                [else (forget!)])))
      (hash-set! settling column settle!)
      (call-after 300 settle!)))
  ;; the widths that are not in the file yet, by the column's number: what puts each there. Saving and closing don't wait for the 300 ms
  (define settling (make-hasheqv))
  (define (area-of range) (area (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range)))
  (define (pressed e)
    (and (shortcut? e) (not (grid-view-editing? grid))
         (case (key-event-key e) [(#\c) (copied!) #t] [(#\x) (cut!) #t] [else #f])))
  (define shown-widths
    (computed (lambda ()
                (define s (signal-ref now))
                (define all
                  (for/fold ([all (sheet-widths s)]) ([(c its) (in-hash (signal-ref widths))] #:unless (memv c (vector->list (sheet-hidden-columns s))))
                    (hash-set all (visible-index (sheet-hidden-columns s) c) (unbox its))))
                (if (= (signal-ref text-scale) 1) all (for/fold ([its (hasheqv)]) ([(c w) (in-hash all)]) (hash-set its c (larger w)))))))
  (define usual-width (computed (lambda () (larger (sheet-width first-one)))))
  (define grid
    (grid-view #:source (source-of now marked changes? shown-widths usual-width (lambda () (look-ref (element-look grid) 'font))) #:name name #:grow 1 #:empty "Nothing in it"
               #:frozen-rows (signal-map sheet-frozen-rows now) #:frozen-columns (computed (lambda () (columns-held (signal-ref now) (signal-ref text-scale))))
               #:style-class (signal-map (lambda (s) (if (sheet-grid-lines? s) #f 'no-grid-lines)) now)     ; look.rkt has the class
               #:copy #f                 ; the table's, which knows formulas and looks
               #:column-width usual-width
               #:column-widths shown-widths
               #:on-column-resize sized
               #:row-height (computed (lambda ()
                                        (define s (signal-ref now))
                                        (define times (signal-ref text-scale))
                                        (define-values (heights usual wrapped) (values (sheet-heights s) (* times (sheet-height s)) (rows-that-wrap s)))
                                        (if (and (hash-empty? heights) (hash-empty? wrapped))
                                            usual
                                            (lambda (r) (let ([its (hash-ref heights r #f)]) (if its (* times its) (hash-ref wrapped r usual)))))))
               #:on-key pressed
               #:on-edit (lambda (e) (typed! (area-of (cell-edit-range e)) (cell-edit-text e)))
               #:on-clear (lambda (range) (when (signal-peek changes?) (cleared! (area-of range))))
               #:on-row-add (and added! (lambda (c text) (added! c text)))
               #:on-column-move (lambda (first last before) (and (signal-peek changes?) (moved! first last before)))
               #:column-menu menu
               #:on-select (lambda (_selection) (on-select))))
  ;; whether a cell can be changed is told to assistive technology, and is no part of the source's revision
  (while-attached! grid
    (lambda ()
      (invalidate! grid '(accessibility))
      (signal-observe! changes? (lambda (_) (invalidate! grid '(accessibility))))))
  (values grid (lambda ()
                 (grid-view-commit! grid)
                 (for ([settle! (in-list (hash-values settling))]) (settle!)))))
;; How many of the first columns stay while the others scroll: those that the file has frozen, as long as they leave room for the others.
(define most-held 600)       ; pixels
(define (columns-held s times)
  (for/fold ([n 0] [wide 0] #:result n) ([c (in-range (sheet-frozen-columns s))])
    (define now (+ wide (* times (hash-ref (sheet-widths s) c (sheet-width s)))))
    #:break (> now most-held)
    (values (add1 n) now)))
(define (sheet-grid-go! grid row column)
  (grid-view-select! grid (list 'cell row column))
  (grid-view-scroll-to! grid row column))
(define (sheet-grid-cell grid) (grid-view-active-cell grid))

;; A sheet of Excel's goes on past its last cell; shown are at least so many.
(define-values (least-rows least-columns more-rows) (values 100 26 50))
;; widths, usual-width: signals, of the columns, in pixels. font: gives the grid's own.
(define (source-of now marked changes? widths usual-width font)
  (define styles (make-hash))         ; (list look colour borders words?) -> its cell-style or #f
  (define asked #f)                   ; the looks that were asked about last, and whether they are plain: the first bold cell can come at any time
  (define (plain-now? s)
    (unless (and asked (eq? (car asked) (sheet-looks s))) (set! asked (cons (sheet-looks s) (plain? s))))
    (cdr asked))
  (define (style-at s r c)
    (define found (cell-at s r c))
    ;; words, and not numbers, go on over the empty cells beside them
    (define words? (and found (string? (cell-value found))))
    (cond
      [(plain-now? s) (and words? (not (eq? (cell-align s found) 'end)) plain-words)]     ; a CSV file's numbers are words too, at the right
      [else
       (define l (look-at s r c found))
       (define borders (borders-at s r c l))
       (define-values (_text color) (if (real? (and found (cell-value found))) (cell-shown s found) (values #f #f)))
       (hash-ref! styles (list l color borders words?) (lambda () (style-of l color borders words?)))]))
  ;; A number that is cut reads as another one.
  (define (text-at sheet-and-widths r c)
    (define-values (s widths) (values (car sheet-and-widths) (cdr sheet-and-widths)))
    (define found (cell-at s r c))
    (cond
      [(and found (or (real? (cell-value found)) (and (string? (cell-value found)) (plain-now? s) (eq? (cell-align s found) 'end))))
       (define its-style (style-at s r c))
       (define its-font (if its-style (text-style-font (font) (cell-style-text its-style)) (font)))
       (define room (- (for/sum ([column (in-inclusive-range c (last-column s r c))]) (hash-ref widths column (signal-peek usual-width))) (* 2 cell-inset)))
       (or (cell-fitted s found (lambda (text) (<= (text-wide text its-font) (+ room 1/2)))) (hashes (text-wide (cell-text s r c) its-font) its-font))]
      [else (cell-text s r c)]))
  ;; the marks come after the change that they are of, and go without one
  (define sheet-and-marks (signal-map cons now marked #:equal? (lambda (a b) (and (eq? (car a) (car b)) (eq? (cdr a) (cdr b))))))
  (grid-source #:revision sheet-and-marks
               #:rows (kept-while now (lambda (s) (max (sheet-rows s) (min (max least-rows (+ (sheet-rows s) more-rows)) (sheet-most-rows s)))))
               ;; an empty file has a column to type in
               #:columns (kept-while now (lambda (s) (max 1 (sheet-columns s) (min (max least-columns (add1 (sheet-columns s))) (sheet-most-columns s)))))
               #:cell (cell-by-block (computed (lambda () (cons (signal-ref now) (signal-ref widths)))) text-at)
               #:cell-edit-text (lambda (r c) (text-to-edit (signal-peek now) r c))
               #:column-label (kept-while now (lambda (s c) (column-letters (column-number s c))))
               #:row-label (kept-while now (lambda (s r) (number->string (add1 (row-number s r)))))
               #:align (cell-by-block now (lambda (s r c) (cell-align s (cell-at s r c))))
               #:editable? (cell-by-block changes? (lambda (yes? _r _c) yes?))
               #:cell-style (cell-by-block sheet-and-marks
                                           (lambda (sheet-and-marked r c)
                                             (define-values (s its) (values (car sheet-and-marked) (cdr sheet-and-marked)))
                                             (define style (style-at s r c))
                                             (if (and (positive? (hash-count its)) (hash-ref its (cons (row-number s r) (column-number s c)) #f)) (with-mark style) style)))
               ;; for a cell and for all that show, which are asked for at every move and frame
               #:merges (kept-while now (lambda (s range)
                                          (if (sheet-merged? s)
                                              (for/list ([m (in-list (merges-in (sheet-merges s) (grid-range-top range) (grid-range-left range) (grid-range-bottom range)
                                                                                (grid-range-right range)))])
                                                (grid-range (merge-top m) (merge-left m) (merge-bottom m) (merge-right m)))
                                              '())))))

;; A frame, which an emptied cell shows too. The green is that of the marks in a text, on a light and on a dark ground.
(define mark-line (cell-line #:color "#2a9d4a" #:width 2))
(define mark (cell-border #:top mark-line #:right mark-line #:bottom mark-line #:left mark-line))
(define (with-mark style)
  (if style
      (cell-style #:text (cell-style-text style) #:fill (cell-style-fill style) #:wrap? (cell-style-wrap? style) #:vertical-align (cell-style-vertical-align style)
                  #:overflow? (cell-style-overflow? style) #:border mark)
      (cell-style #:border mark)))

;; The last column of a cell, which may be merged with others.
(define (last-column s r c)
  (if (sheet-merged? s)
      (for/fold ([to c]) ([m (in-list (merges-in (sheet-merges s) r c r c))]) (max to (merge-right m)))
      c))
(define cell-inset 6)           ; pixels, that Rally's grid leaves beside a cell's text
(define (text-wide text font) (text-layout-width (lay-out-text (list (styled-run text font "#000000")))))
;; In place of a number that has no room, as Excel does. They are as wide as the number, so that a double click on the column's edge makes it wide enough.
(define (hashes wide font) (make-string (add1 (inexact->exact (ceiling (/ wide (text-wide "#" font))))) #\#))

;; The rows whose texts go on in more lines are as high as those are, unless the file has a height for them.
(define (rows-that-wrap s)
  (if (for/or ([l (in-vector (sheet-looks s))]) (look-wrap? l))
      (for/fold ([wrapped (hasheqv)]) ([l (in-vector (sheet-lines s))])
        (if (for/or ([c (in-vector (line-cells l))]) (and (cell-value c) (look-wrap? (look-at s (line-row l) (cell-column c) c))))
            (hash-set wrapped (line-row l) 'content)
            wrapped))
      (hasheqv)))
;; No cell has a look of its own, as in a CSV file.
(define (plain? s) (not (for/or ([l (in-vector (sheet-looks s))]) (and (style-of l #f (look-borders l) #f) #t))))
(define plain-words (cell-style #:overflow? #t))

;; borders: those to draw. words?: whether the cell has words. #f for a look that is only a number format. A colour that the number asks for wins. On a fill without one the ink is black or white, since
;; the window's own may be either.
(define (style-of l number-color borders words?)
  (define fill (look-fill l))
  (define color (or number-color (look-color l) (and fill (if (light? fill) "#000000" "#ffffff"))))
  ;; the widths of the columns are for the file's font: in another one, larger than the grid's own, numbers would be cut
  (define its-font (let ([f (look-font l)]) (and f (font-there? (car f)) f)))
  (define times (if its-font (* 4/3 1/13 (cdr its-font)) (look-size l)))         ; of the grid's own font, which has 13 pixels
  (define size (and times (max 1/4 (min 8 times))))
  (define dressed? (or color fill size its-font (look-bold? l) (look-italic? l) (look-underline? l) (look-strike? l) (look-wrap? l) (not (eq? (look-vertical l) 'bottom))))
  (and (or dressed? words? (pair? borders))
       (cell-style #:text (text-style #:color color #:weight (and (look-bold? l) 'bold) #:slant (and (look-italic? l) 'italic)
                                      #:underline (and (look-underline? l) 'line) #:strike (and (look-strike? l) 'line) #:family (and its-font (car its-font)) #:size size)
                   #:fill fill #:wrap? (look-wrap? l) #:overflow? (and words? (not (look-wrap? l)))
                   #:vertical-align (if dressed? (look-vertical l) 'center)         ; as the cells beside it that have no style
                   #:border (and (pair? borders) (border-of borders fill)))))
;; Black is the ink's own colour, which the window's look decides unless the cell has a fill.
(define (border-of borders fill)
  (define ink (and fill (if (light? fill) "#000000" "#ffffff")))
  (define (line side)
    (define its (findf (lambda (b) (eq? (border-side b) side)) borders))
    (and its
         (cell-line #:color (let ([c (border-color its)]) (if (and c (not (string=? c "#000000"))) c ink))
                    #:width (case (border-kind its)
                              [(medium mediumDashed mediumDashDot mediumDashDotDot slantDashDot) 2]
                              [(thick double) 3]
                              [else 1])
                    #:kind (case (border-kind its)
                             [(double) 'double]
                             [(hair dotted) 'dotted]
                             [(dashed mediumDashed dashDot mediumDashDot dashDotDot mediumDashDotDot slantDashDot) 'dashed]
                             [else 'solid]))))
  (cell-border #:top (line 'top) #:right (line 'right) #:bottom (line 'bottom) #:left (line 'left)))
(define (light? color)
  (define (channel i) (string->number (substring color i (+ i 2)) 16))
  (> (+ (* 299 (channel 1)) (* 587 (channel 3)) (* 114 (channel 5))) 140000))
