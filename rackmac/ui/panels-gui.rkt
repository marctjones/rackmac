#lang racket/base
;; The panels on racket/gui: the window's right-hand slot, where the panels registered with #:place
;; 'right appear, each drawn by rackmac/ui/panel-view.rkt, and the dialog a #:place 'dialog panel
;; opens in. Which panels are shown is panels.rkt's (GUI-free); this module draws that state and
;; installs itself there (set-panel-shell!) as it loads. The racket/gui app loads it (app.rkt).
;; frame.rkt only places the slot and shows or hides it; this module decides what is in it. A
;; 'sidebar panel with a list view is a section of the Library sidebar (library/sidebar.rkt draws it
;; with ui/outline.rkt's list); make-sidebar-panel-view, the bench-table.rkt drawing, is still
;; called only by tests.
(require racket/class racket/gui/base racket/list
         "../panel.rkt" "../panels.rkt" "../hook.rkt" "../frame.rkt" "../editor.rkt" "panel-view.rkt" "layout.rkt" "tokens.rkt"
         (only-in "controls/main.rkt" button-control%))
(provide make-panel-dialog make-sidebar-panel-view)

;; ---- 'sidebar panels -------------------------------------------------------------------------

;; A 'sidebar panel's view, its rows painted on the bench (rackmac/ui/bench-table.rkt), in parent.
;; The caller disposes it (dispose!) when the sidebar drops it, which removes its hooks.
(define sidebar-views (make-hasheq))   ; name -> the latest panel-view% made for it
(define (make-sidebar-panel-view parent name)
  (define p (find-panel name))
  (unless (and p (eq? (panel-place p) 'sidebar))
    (raise-argument-error 'make-sidebar-panel-view "the name of a registered 'sidebar panel" name))
  (define v (new panel-view% [parent parent] [panel p] [surface 'bench]))
  (hash-set! sidebar-views name v)
  v)

;; Is a 'sidebar panel drawn? Only while a sidebar view of it exists and is not disposed. A section
;; library/sidebar.rkt hosts is not such a view, so it never says it is shown (a View command's tick)
;; yet: PLATFORM-DESIGN §3, G2, still open.
(define (sidebar-drawn? name)
  (define v (hash-ref sidebar-views name #f))
  (and v (not (send v is-disposed?)) (eq? (send v get-panel) (find-panel name))))

;; ---- 'dialog panels ----------------------------------------------------------------------------

;; A 'dialog panel in a dialog% of its own, with Close, unshown (tests drive it): (values dialog view).
;; Close is Rackmac's own button and the dialog's default, so Return closes it, as Escape does.
(define (make-panel-dialog name)
  (define p (find-panel name))
  (unless (and p (eq? (panel-place p) 'dialog))
    (raise-argument-error 'make-panel-dialog "the name of a registered 'dialog panel" name))
  (define dlg (new dialog% [label (panel-title p)] [parent (ui-parent)] [width 420] [style '(resize-border)]))
  (define v (new panel-view% [parent dlg] [panel p]))
  (define buttons (new horizontal-panel% [parent dlg] [alignment '(right center)] [stretchable-height #f]
                       [border dialog-border]))
  (new button-control% [label "Close"] [parent buttons] [default? #t] [callback (lambda (b e) (send dlg show #f))])
  (values dlg v))

;; Shows it until the person closes it.
(define (show-dialog! name)
  (define-values (dlg v) (make-panel-dialog name))
  (send dlg show #t)
  (send v dispose!))

;; Each main window has its own slot and views (frame.rkt): these are the current window's, and
;; `slots` keeps every window's, by its right slot, for when it is current again.
(define slot #f)            ; the slot's inner column, once the window exists
(define views (make-hasheq)) ; name -> panel-view%
(define slots (make-ephemeron-hasheq)) ; a window's right slot (main-right-slot) -> (cons slot views)

;; Makes the slot's views match what is registered and asked for: a view for each shown
;; panel (in registration order), none for a panel hidden or unloaded (its hooks removed).
(define (rebuild!)
  (when slot
    (set-right-slot-shown! (pair? (sync-views!)))))

;; The views part of rebuild!, without showing or hiding the slot (the builder runs it while the
;; window is still being made). Returns the panels now shown.
(define (sync-views!)
  (define wanted (for/list ([p (in-list (panels-for-place 'right))] #:when (memq (panel-name p) (shown-panel-names))) p))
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
   (set! views (make-hasheq))                               ; a new window: its own views
   (hash-set! slots outer (cons slot views))
   (add-hook! 'theme-changed (lambda () (send rule refresh)))
   (values outer (pair? (sync-views!)))))

(add-hook! 'panels-changed rebuild!)
;; Another window became current: its own slot and views, brought up to the panels asked for now.
(add-hook! 'main-window-changed
           (lambda ()
             (define st (hash-ref slots (main-right-slot) #f))
             (when st
               (set! slot (car st))
               (set! views (cdr st))
               (rebuild!))))

(set-panel-shell! #:rebuild rebuild!
                  #:view-for (lambda (name) (hash-ref views name #f))
                  #:show-dialog show-dialog!
                  #:sidebar-drawn? sidebar-drawn?
                  #:make-view (lambda (parent p) (new panel-view% [parent parent] [panel p])))
