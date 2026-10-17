#lang racket/base
;; The window's right-hand slot (DESIGN.md §1, Shared foundations item 6;
;; docs/TEXT-FIRST-SURFACES-DESIGN.md §6): the place panels registered with #:place 'right appear,
;; each drawn by rackmac/ui/panel-view.rkt. frame.rkt only places the slot and shows or hides it;
;; this module decides what is in it. A panel shows once something asks for it (its own View
;; command, usually); the slot is shown exactly while at least one of its panels is.
(require racket/class racket/gui/base racket/list
         "panel.rkt" "hook.rkt" "frame.rkt" "ui/panel-view.rkt" "ui/layout.rkt" "ui/tokens.rkt")
(provide panel-shown? set-panel-shown! panel-view-for shown-panel-names)

(define shown '())          ; names of the panels asked for, in the order asked
(define slot #f)            ; the slot's inner column, once the window exists
(define views (make-hasheq)) ; name -> panel-view%

(define (panel-shown? name) (and (memq name shown) (find-panel name) #t))
(define (shown-panel-names) (filter find-panel shown))
(define (panel-view-for name) (hash-ref views name #f))

(define (set-panel-shown! name on?)
  (set! shown (if on? (if (memq name shown) shown (append shown (list name))) (remq name shown)))
  (rebuild!))

;; Makes the slot's views match what is registered and asked for: a view for each shown
;; panel (in registration order), none for a panel hidden or unloaded (its hooks removed).
(define (rebuild!)
  (when slot
    (set-right-slot-shown! (pair? (sync-views!)))))

;; The views part of rebuild!, without showing or hiding the slot (the builder runs it while the
;; window is still being made). Returns the panels now shown.
(define (sync-views!)
  (define wanted (for/list ([p (in-list (panels-for-place 'right))] #:when (memq (panel-name p) shown)) p))
  (for ([(name v) (in-hash (hash-copy views))])
    (unless (and (memq (find-panel name) wanted) (eq? (send v get-panel) (find-panel name)))
      (send v dispose!)
      (hash-remove! views name)))
  (for ([p (in-list wanted)] #:unless (hash-ref views (panel-name p) #f))
    (hash-set! views (panel-name p) (new panel-view% [parent slot] [panel p])))
  (send slot change-children
        (lambda (cs) (for/list ([p (in-list wanted)]) (hash-ref views (panel-name p)))))
  wanted)

;; The 1 px rule between the document and the slot, in the paper's stroke color.
(define slot-rule%
  (class canvas%
    (super-new [style '(no-focus)] [min-width 1] [stretchable-width #f])
    (inherit get-client-size get-dc)
    (define/override (on-paint)
      (define-values (w h) (get-client-size))
      (define dc (get-dc))
      (send dc set-pen (token 'stroke) 1 'solid)
      (send dc set-brush (token 'stroke) 'solid)
      (send dc draw-rectangle 0 0 (max 1 w) h))))

(register-right-slot!
 (lambda (parent)
   (define outer (new horizontal-panel% [parent parent] [spacing 0] [border 0]
                      [min-width right-slot-width] [stretchable-width #f]))
   (define rule (new slot-rule% [parent outer]))
   (set! slot (new vertical-panel% [parent outer] [spacing 0] [border 0]))
   (for ([v (in-hash-values views)]) (send v dispose!))    ; a previous window's views
   (hash-clear! views)
   (add-hook! 'theme-changed (lambda () (send rule refresh)))
   (values outer (pair? (sync-views!)))))

(add-hook! 'panels-changed rebuild!)
