#lang rackmac/part
;; Sheets in a pane: a line with the whole content of the chosen cell, the table with its charts beside it, and the sheets' tabs below. Find opens a bar above.
(require racket/list racket/string rackmac/elements rackmac/sheets rackmac/shell)
(provide table-view)

;; name: under which the sheets are in what was computed from the document: one, a list of them, or a string that says why there are none.
(define (table-view p name)
  (element-view "Table" (lambda () (table p name))))

(define (table p name)
  (define read (signal-map (lambda (all) (and all (hash-ref all name #f))) (document-pane-derived p)))
  (define places (make-hasheqv))      ; the number of a sheet -> its chosen cell, for when the document is read again
  (define shown (signal 0))
  (signal-view #:grow 1 read
               (lambda (now)
                 (cond [(not now) (said-instead "Reading the file\u2026")]
                       [(string? now) (said-instead now)]
                       [else (sheets-pane p (if (sheet? now) (list now) now) shown places)]))))
(define (said-instead words) (column #:grow 1 #:padding 24 (text words #:wrap? #t #:live 'polite)))

(define (sheets-pane p sheets shown places)
  (when (>= (signal-peek shown) (length sheets)) (signal-set! shown 0))
  (define grids (make-hasheqv))       ; made when their sheet is first chosen, and kept
  (define place (signal ""))
  (define content (signal ""))
  (define (number) (signal-peek shown))
  (define (sheet-now) (list-ref sheets (number)))
  (define (grid-now) (grid-of (number)))
  (define (grid-of i)
    (or (hash-ref grids i #f)
        (let* ([s (list-ref sheets i)] [grid (sheet-grid s #:name (if (string=? (sheet-name s) "") "Table" (sheet-name s)) #:on-select tell!)])
          (hash-set! grids i grid)
          ((document-pane-attach! p) grid)
          (define before (hash-ref places i #f))
          (when before (call-soon (lambda () (sheet-grid-go! grid (car before) (cdr before)))))
          grid)))

  ;; The table, and the sheet's charts at its right; a sheet that is only charts has no table.
  (define panes (make-hasheqv))
  (define charts? (signal #t))
  (define (pane-of i)
    (or (hash-ref panes i #f)
        (let* ([s (list-ref sheets i)] [charts (sheet-charts s)]
               [made (cond [(null? charts) (grid-of i)]
                           [(sheet-empty? s) (charts-pane s charts)]
                           [else (row #:grow 1 #:align 'stretch
                                      (column #:grow 3 #:align 'stretch (grid-of i))
                                      (column #:grow 2 #:align 'stretch #:visible? charts? (charts-pane s charts)))])])
          (hash-set! panes i made)
          made)))

  ;; Says what is chosen in the sheet that shows: here, and to the window for Copy.
  (define (tell!)
    (define s (sheet-now))
    (define grid (grid-now))
    (define cell (sheet-grid-cell grid))
    (when cell (hash-set! places (number) cell))
    (signal-set! place (if cell (sheet-place-name s (car cell) (cdr cell)) ""))
    (signal-set! content (if cell (one-line (sheet-cell-content s (car cell) (cdr cell))) ""))
    ((document-pane-chosen! p) (sheet-selection s grid)))

  (define find (make-finder sheet-now grid-now))
  (define notes (signal-map (lambda (i) (string-join (sheet-notes (list-ref sheets i)) " ")) shown))
  (define pane
    (column #:grow 1 #:align 'stretch
            (finder-bar find)
            (row #:padding 6 #:gap 8 #:align 'center
                 (text place #:width 72)
                 (text content #:grow 1 #:tooltip (signal-map (lambda (s) (if (string=? s "") #f s)) content))
                 (button (signal-map (lambda (on?) (if on? "Hide Charts" "Show Charts")) charts?) #:action (lambda () (signal-set! charts? (not (signal-peek charts?))))
                         #:visible? (signal-map (lambda (i) (let ([s (list-ref sheets i)]) (and (pair? (sheet-charts s)) (not (sheet-empty? s))))) shown)))
            (column #:visible? (signal-map (lambda (s) (not (string=? s ""))) notes) #:padding 6 (text notes #:wrap? #t))
            (signal-view #:grow 1 shown pane-of)
            (if (> (length sheets) 1)
                (tabs (for/list ([s (in-list sheets)]) (tab (sheet-name s) (lambda () (row))))
                      #:selected shown #:on-change (lambda (i) (signal-set! shown i)) #:name "Sheets")
                (row))))
  (while-attached! pane
    (lambda ()
      ((document-pane-commands! p) (hasheq 'find-in-text (finder-show! find) 'find-next (finder-next! find) 'find-previous (finder-previous! find)))
      (tell!)
      (signal-observe! shown (lambda (_) (tell!)))))
  pane)

;; Each under the name of the cell that it begins in. One that fills its sheet has all the room.
(define (charts-pane s charts)
  (define alone? (and (sheet-empty? s) (null? (cdr charts))))
  (define (shown p height)
    (if (placed-chart-missing p)
        (text (placed-chart-missing p) #:wrap? #t)
        (chart-picture p #:height height)))
  (if alone?
      (column #:grow 1 #:align 'stretch #:padding 12 (shown (car charts) #f))
      (scroll-area #:grow 1
                   (apply column #:align 'stretch #:padding 12 #:gap 12
                          (for/list ([p (in-list charts)])
                            (column #:align 'stretch #:gap 4 (text (string-append "Chart at " (placed-chart-place s p))) (shown p 420)))))))

(define longest 2000)     ; characters of a cell in the line above the table
(define (one-line s) (string-replace (if (> (string-length s) longest) (string-append (substring s 0 longest) "\u2026") s) "\n" " "))

;; ---- Find -------------------------------------------------------------------------------------------

(struct finder (bar show! next! previous!))

;; Goes from cell to cell in the sheet that shows, and from its end on at its start. A long sheet is searched in pieces, and the window does
;; what else there is to do between two of them. What is typed meanwhile begins another search, which ends this one.
(define (make-finder sheet-now grid-now)
  (define open? (signal #f))
  (define words (signal ""))
  (define case? (signal #f))
  (define said (signal ""))
  (define any? (signal-map (lambda (w) (not (string=? w ""))) words))
  (define search-number 0)

  (define (look! from back?)
    (set! search-number (add1 search-number))
    (define mine search-number)
    (define-values (s grid sought) (values (sheet-now) (grid-now) (signal-peek words)))
    (define (go from round?)
      (when (= mine search-number)
        (define found (sheet-search s sought #:from from #:case? (signal-peek case?) #:back? back?))
        (cond [(vector? found) (call-soon (lambda () (go (cons (vector-ref found 0) (vector-ref found 1)) round?)))]
              [(pair? found) (signal-set! said (sheet-place-name s (car found) (cdr found)))
                             (sheet-grid-go! grid (car found) (cdr found))]
              [round? (signal-set! said "No match")]
              [else (go (if back? past-the-end '(0 . -1)) #t)])))
    (cond [(signal-peek any?) (signal-set! said "") (go from #f)]
          [else (signal-set! said "")]))
  (define past-the-end '(2000000 . 0))
  (define (cell-now) (or (sheet-grid-cell (grid-now)) '(0 . -1)))
  (define (next!) (if (signal-peek any?) (look! (cell-now) #f) (show!)))
  (define (previous!) (if (signal-peek any?) (look! (cell-now) #t) (show!)))
  ;; As it is typed, the first match from the chosen cell on, itself too.
  (define (from-here!) (let ([c (cell-now)]) (look! (cons (car c) (sub1 (cdr c))) #f)))

  (define field
    (text-field words #:name "Find" #:placeholder "Find" #:width 200
                #:on-edit (lambda (w) (signal-set! words w) (from-here!)) #:on-enter (lambda (_) (next!))))
  (define (show!)
    (signal-set! open? #t)
    (focus! field)
    (text-field-select-all! field))
  (define (hide!)
    (signal-set! open? #f)
    (focus! (grid-now)))
  (finder (column #:visible? open? #:padding 6 #:align 'stretch #:keys (hash 'escape hide!)
                  (wrap-row #:gap 6
                            field
                            (button "Previous" #:enabled? any? #:action previous!)
                            (button "Next" #:enabled? any? #:action next!)
                            (checkbox "Match case" #:checked? case? #:on-change (lambda (on?) (signal-set! case? on?) (from-here!)))
                            (text said #:live 'polite)
                            (icon-button 'dismiss #:name "Close Find" #:action hide!)))
          show! next! previous!))
