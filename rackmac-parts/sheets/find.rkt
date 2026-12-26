#lang rackmac/part
;; Find and Replace in the sheet that shows: a bar above the table.
(require rackmac/elements rackmac/sheets "grid.rkt")
(provide (struct-out finder) make-finder)

(struct finder (bar show! next! previous!))

;; Goes from cell to cell, and from the sheet's end on at its start, or with All sheets at that of the next one. A long sheet is searched in pieces, and the
;; window does what else there is to do between two of them. What is typed meanwhile begins another search, which ends this one.
;; sheets-now: a list of all sheets, as they show; number: which of them shows; go-to!: (number row column) shows a cell. change!: (change label) makes a change,
;; and gives a string if it was refused. replaces?: whether there is Replace.
(define (make-finder sheets-now number go-to! grid-now change! #:replaces? [replaces? #t])
  (define (sheet-now) (list-ref (sheets-now) (number)))
  (define several? (pair? (cdr (sheets-now))))
  (define open? (signal #f))
  (define words (signal ""))
  (define new (signal ""))
  (define case? (signal #f))
  (define whole? (signal #f))
  (define column? (signal #f))
  (define all-sheets? (signal #f))
  (define said (signal ""))
  (define any? (signal-map (lambda (w) (not (string=? w ""))) words))
  (define search-number 0)
  ;; the column that is searched, or #f for all
  (define (column-now) (and (signal-peek column?) (let ([c (sheet-grid-cell (grid-now))]) (and c (cdr c)))))

  (define (look! from back?)
    (set! search-number (add1 search-number))
    (define mine search-number)
    (define-values (sheets sought column all?) (values (sheets-now) (signal-peek words) (column-now) (signal-peek all-sheets?)))
    ;; sheets-left: how many are still to be searched after this one, the first of them again from its other end
    (define (go i from sheets-left)
      (when (= mine search-number)
        (define s (list-ref sheets i))
        (define found (sheet-search s sought #:from from #:case? (signal-peek case?) #:whole? (signal-peek whole?) #:column column #:back? back?))
        (cond [(vector? found) (call-soon (lambda () (go i (cons (vector-ref found 0) (vector-ref found 1)) sheets-left)))]
              [(pair? found) (define place (sheet-place-name s (car found) (cdr found)))
                             (signal-set! said (if all? (format "~a: ~a" (sheet-name s) place) place))
                             (go-to! i (car found) (cdr found))]
              [(zero? sheets-left) (signal-set! said "No match")]
              [else (go (if all? (modulo ((if back? sub1 add1) i) (length sheets)) i) (if back? past-the-end '(0 . -1)) (sub1 sheets-left))])))
    (cond [(signal-peek any?) (signal-set! said "") (go (number) from (if all? (length sheets) 1))]
          [else (signal-set! said "")]))
  (define past-the-end '(2000000 . 0))
  (define (cell-now) (or (sheet-grid-cell (grid-now)) '(0 . -1)))
  (define (next!) (if (signal-peek any?) (look! (cell-now) #f) (show!)))
  (define (previous!) (if (signal-peek any?) (look! (cell-now) #t) (show!)))
  ;; As it is typed, the first match from the chosen cell on, itself too.
  (define (from-here!) (let ([c (cell-now)]) (look! (cons (car c) (sub1 (cdr c))) #f)))

  ;; what replacing in an area of a sheet is, and in how many cells
  (define (replacing s where) (replaced s where (signal-peek words) (signal-peek new) #:case? (signal-peek case?) #:whole? (signal-peek whole?)))
  (define (replace-one!)
    (define c (sheet-grid-cell (grid-now)))
    (when (and c (signal-peek any?))
      (define-values (change _count) (replacing (sheet-now) (area (car c) (cdr c) (car c) (cdr c))))
      (unless (and change (string? (change! change "Replace"))) (next!))))
  (define (replace-all!)
    (define c (column-now))
    (define-values (changes count)
      (for/fold ([changes '()] [count 0]) ([s (in-list (if (signal-peek all-sheets?) (sheets-now) (list (sheet-now))))])
        (define-values (change n) (replacing s (area 0 (or c 0) (max 0 (sub1 (sheet-rows s))) (or c (max 0 (sub1 (sheet-columns s)))))))
        (values (if change (cons (if (signal-peek all-sheets?) (list 'on (sheet-name s) change) change) changes) changes) (+ count n))))
    ;; of all sheets it is one change, so that one Undo takes it back
    (define refused? (and (pair? changes) (string? (change! (if (null? (cdr changes)) (car changes) (cons 'all (reverse changes))) "Replace"))))
    (signal-set! said (cond [refused? ""] [else (case count [(0) "No match"] [(1) "Replaced in 1 cell"] [else (format "Replaced in ~a cells" count)])])))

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
                            (if several? (option "All sheets" all-sheets?) (row))
                            (text said #:live 'polite)
                            (icon-button 'dismiss #:name "Close Find" #:action hide!))
                  (wrap-row #:gap 6 #:visible? replaces?
                            (text-field new #:name "Replace With" #:placeholder "Replace with" #:width 200 #:on-edit (lambda (w) (signal-set! new w)))
                            (button "Replace" #:enabled? any? #:action replace-one!)
                            (button "Replace All" #:enabled? any? #:action replace-all!)))
          show! next! previous!))
