#lang rackmac/part
;; Counts something, such as the people who come in: a panel of its own beside the documents, a command that adds one, and that
;; command in the Tools menu and the toolbar.
(require rackmac/views rackmac/shell)
(provide start)

(define count 0)
(define (add! n)
  (set! count (max 0 (+ count n)))
  (view-changed! tally))

;; What the panel shows now, and what a press of one of its buttons does.
(define (describe)
  (column/data #:padding 12 #:gap 8
               (text/data (format "Counted: ~a" count))
               (button/data "One More" #:action 'more)
               (button/data "One Less" #:action 'less #:enabled? (> count 0))
               (button/data "Start Again" #:action 'again #:enabled? (> count 0))))
(define (happened event)
  (case (view-event-id event)
    [(more) (add! 1)]
    [(less) (add! -1)]
    [(again) (add! (- count))]))
(define tally (described-view "Tally" describe #:on-event happened))

(define (start _grants)
  (register! 'panel 'tally (panel "Tally" 'right tally))
  (register! 'command 'count-one
             (make-command 'count-one (lambda (_context) (add! 1))
                           #:title "Count One More"
                           #:help "Adds one to the tally."))
  ;; the command first, then what runs it
  (register! 'menu-item 'count-one (menu-item 'count-one 'tools 50 10))
  (register! 'toolbar-item 'count-one (toolbar-item 'count-one 'add 50 10)))
