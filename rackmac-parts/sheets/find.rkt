#lang rackmac/part
;; Find and Replace in the sheet that shows: a bar above the table.
(require rackmac/elements rackmac/sheets)
(provide (struct-out finder) make-finder)

(struct finder (bar show! next! previous!))

;; Goes from cell to cell, and from the sheet's end on at its start. A long sheet is searched in pieces, and the window does
;; what else there is to do between two of them. What is typed meanwhile begins another search, which ends this one.
;; change!: (change label) makes a change of the sheet. replaces?: whether there is Replace.
(define (make-finder sheet-now grid-now change! #:replaces? [replaces? #t])
  (define open? (signal #f))
  (define words (signal ""))
  (define new (signal ""))
  (define case? (signal #f))
  (define whole? (signal #f))
  (define column? (signal #f))
  (define said (signal ""))
  (define any? (signal-map (lambda (w) (not (string=? w ""))) words))
  (define search-number 0)
  ;; the column that is searched, or #f for all
  (define (column-now) (and (signal-peek column?) (let ([c (sheet-grid-cell (grid-now))]) (and c (cdr c)))))

  (define (look! from back?)
    (set! search-number (add1 search-number))
    (define mine search-number)
    (define-values (s grid sought column) (values (sheet-now) (grid-now) (signal-peek words) (column-now)))
    (define (go from round?)
      (when (= mine search-number)
        (define found (sheet-search s sought #:from from #:case? (signal-peek case?) #:whole? (signal-peek whole?) #:column column #:back? back?))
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

  ;; where: an area
  (define (replace! where)
    (define-values (change count) (replaced (sheet-now) where (signal-peek words) (signal-peek new) #:case? (signal-peek case?) #:whole? (signal-peek whole?)))
    (when change (change! change "Replace"))
    count)
  (define (replace-one!)
    (define c (sheet-grid-cell (grid-now)))
    (when (and c (signal-peek any?))
      (replace! (area (car c) (cdr c) (car c) (cdr c)))
      (next!)))
  (define (replace-all!)
    (define s (sheet-now))
    (define c (column-now))
    (define count (replace! (area 0 (or c 0) (max 0 (sub1 (sheet-rows s))) (or c (max 0 (sub1 (sheet-columns s)))))))
    (signal-set! said (case count [(0) "No match"] [(1) "Replaced in 1 cell"] [else (format "Replaced in ~a cells" count)])))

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
  (define (option label its) (checkbox label #:checked? its #:on-change (lambda (on?) (signal-set! its on?) (from-here!))))
  (finder (column #:visible? open? #:padding 6 #:gap 6 #:align 'stretch #:keys (hash 'escape hide!)
                  (wrap-row #:gap 6
                            field
                            (button "Previous" #:enabled? any? #:action previous!)
                            (button "Next" #:enabled? any? #:action next!)
                            (option "Match case" case?)
                            (option "Whole cell" whole?)
                            (option "This column only" column?)
                            (text said #:live 'polite)
                            (icon-button 'dismiss #:name "Close Find" #:action hide!))
                  (wrap-row #:gap 6 #:visible? replaces?
                            (text-field new #:name "Replace With" #:placeholder "Replace with" #:width 200 #:on-edit (lambda (w) (signal-set! new w)))
                            (button "Replace" #:enabled? any? #:action replace-one!)
                            (button "Replace All" #:enabled? any? #:action replace-all!)))
          show! next! previous!))
