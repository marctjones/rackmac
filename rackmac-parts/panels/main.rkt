#lang rackmac/part
;; Where a side panel goes beside the documents, and how its rows are drawn: a list, or a tree where rows have others below them.
;; The window gives the words of the rows and does the rest: Copy, Find, the menus and the commands.
(require rackmac/elements rackmac/shell racket/list racket/set)
(provide start)

(define (start _grants) (provide-service! 'panels #:place place #:view view))

;; ---- where it goes ------------------------------------------------------------------------------------

;; The layout with the panel in front: where it is, or else as the last tab of its side.
(define (place name where layout)
  (define side (case-side where))
  (define there? (for/or ([s (in-list (dock-layout-sides layout))]) (eq? (dock-side-side s) side)))
  (define with-side
    (if there?
        layout
        (apply dock-layout (dock-layout-center layout) (append (dock-layout-sides layout) (list (dock-side side (dock-tabs '())))))))
  (dock-insert with-side name (dock-first-group with-side side)))
(define (case-side where) (cond [(eq? where 'sidebar) 'start] [(eq? where 'right) 'end] [else 'bottom]))

;; ---- the rows -----------------------------------------------------------------------------------------

(define (view request)
  (element-view (panel-request-title request) (lambda () (rows-of request))))

(define (rows-of request)
  (define rows (panel-request-rows request))
  (define turned (signal (hash)))    ; the key of a row that the person opened or closed -> whether it is open
  (define (open? row turned) (hash-ref turned (panel-row-key row) (panel-row-open? row)))
  (define (turn! row now) (signal-update! turned (lambda (h) (hash-set h (panel-row-key row) now))))
  ;; While finding, every row that has others below it is open.
  (define expanded
    (signal-map (lambda (rows turned finding?)
                  (let add ([rows rows] [found (hash)])
                    (for/fold ([found found]) ([r (in-list rows)] #:when (pair? (panel-row-children r)))
                      (add (panel-row-children r) (if (or finding? (open? r turned)) (hash-set found (panel-row-key r) #t) found)))))
                rows turned (panel-request-finding? request)))
  (define tick! (panel-request-tick! request))
  (define (tick-here!)
    (define r (find-row (signal-peek rows) (signal-peek (panel-request-at request))))
    (when (and r (panel-row-box? r)) (tick! (panel-row-key r))))
  ;; Rows with boxes are elements of their own, so they have no headings over their columns.
  (list-view #:name (panel-request-title request) #:grow 1 #:columns (and (not tick!) (panel-request-columns request))
             #:row (and tick! (lambda (r _selected?) (row-with-box request r)))
             #:keys (if tick! (hash #\space tick-here!) (hash))
             #:source (panel-request-source request) #:expanded expanded #:on-expand turn!
             #:selected (panel-request-at request) #:on-select (lambda (r) (signal-set! (panel-request-at request) (panel-row-key r)))
             #:selection 'many #:selected-keys (panel-request-chosen request)
             #:on-select-keys (lambda (keys) (signal-set! (panel-request-chosen request) keys))
             #:activate-on (panel-request-activate-on request)
             #:on-activate (lambda (r)
                             (cond [(panel-row-opens? r) ((panel-request-open request) (panel-row-key r))]
                                   [(pair? (panel-row-children r)) (turn! r (not (open? r (signal-peek turned))))]))
             #:copy #f                   ; what is chosen in a panel the window copies, as what it is and not as the row's words
             #:empty (panel-request-empty request)))

(define (find-row rows key) (for/or ([r (in-list rows)]) (if (equal? (panel-row-key r) key) r (find-row (panel-row-children r) key))))
(define (row-with-box request r)
  (define key (panel-row-key r))
  (define cells (panel-row-cells r))
  (define title (if (null? cells) "" (first cells)))
  (define widths (map second (or (panel-request-columns request) '())))
  (row #:gap 6 #:align 'center #:grow 1
       (and (panel-row-box? r)
            (checkbox "" #:name (string-append "Done: " title) #:checked? (signal-map (lambda (keys) (set-member? keys key)) (panel-request-ticked request))
                      #:on-change (lambda (_on?) ((panel-request-tick! request) key))))
       (text title #:grow 1)
       (for/list ([c (in-list (if (null? cells) '() (rest cells)))] [i (in-naturals 1)] #:unless (string=? c ""))
         (text c #:width (and (< i (length widths)) (list-ref widths i)) #:foreground 'text-2))))
