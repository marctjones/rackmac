#lang rackmac/part
;; Where a side panel goes beside the documents, and how its rows are drawn: a list, or a tree where rows have others below them.
;; The window gives the words of the rows and does the rest: Copy, Find, the menus and the commands.
(require rackmac/elements rackmac/shell)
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
  (list-view #:name (panel-request-title request) #:grow 1 #:columns (panel-request-columns request)
             #:source (panel-request-source request) #:expanded expanded #:on-expand turn!
             #:selected (panel-request-at request) #:on-select (lambda (r) (signal-set! (panel-request-at request) (panel-row-key r)))
             #:selection 'many #:selected-keys (panel-request-chosen request)
             #:on-select-keys (lambda (keys) (signal-set! (panel-request-chosen request) keys))
             #:activate-on (panel-request-activate-on request)
             #:on-activate (lambda (r)
                             (cond [(panel-row-opens? r) ((panel-request-open request) (panel-row-key r))]
                                   [(pair? (panel-row-children r)) (turn! r (not (open? r (signal-peek turned))))]))
             #:empty (panel-request-empty request)))
