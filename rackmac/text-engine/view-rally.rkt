#lang racket/base
;; The new engine's view in a Rally element (Rackmac on Rally, with no racket/gui: rally#20's proof
;; of concept). view-core.rkt's view runs over rally-view-host%, which a text-view element owns:
;; the element's paint draws the view, and Rally's input events reach the view as the racket/gui-style
;; key and mouse events it reads (key-code, x and y, the modifier keys). An input method's
;; composition and committed text, and the caret's rectangle for its candidate window, go through
;; Rally's text events and 'caret-rect.
;;
;; (text-view-element view) is the element for a view made with text-view-rally%; documents make such
;; views once set-text-view-class! has installed text-view-rally% (rally-host.rkt).
(require (only-in racket/math exact-ceiling) racket/class racket/contract/base
         "view-core.rkt"
         (only-in "../../rally/element.rkt" define-element properties element-data element-bounds invalidate!
                  element-root element-owner has-state? property)
         (only-in "../../rally/root.rkt" root-focus!)
         (only-in "../../rally/geom.rkt" rect rect-w rect-h size)
         "../../rally/input.rkt")
(provide text-view-rally%
         (contract-out [text-view-element (->* ((is-a?/c text-view-rally%)) (#:grow (>=/c 0)) any/c)]
                       ;; a Rally key as the racket/gui-style key event input.rkt's dispatch-key-event reads,
                       ;; for any Rally element that hands its unused keys to a tab's keymaps (the table grid)
                       [rally-key->key-like (-> key-event? object?)]))

;; ---- racket/gui-style events, read by the view with send ----------------------------------------

;; Rally's modifier names, as the view's event methods read them.
(define (mods-has? mods m) (and (memq m mods) #t))

(define key-like%
  (class object%
    (init-field code mods)
    (super-new)
    (define/public (get-key-code) code)
    (define/public (get-meta-down) (mods-has? mods 'meta))
    (define/public (get-control-down) (mods-has? mods 'control))
    (define/public (get-alt-down) (mods-has? mods 'alt))
    (define/public (get-shift-down) (mods-has? mods 'shift))
    ;; The other key codes racket/gui offers for a layout's shifted or AltGr character: Rally's key
    ;; event already carries the character typed, so there is none (input.rkt's event->key asks).
    (define/public (get-other-shift-key-code) #f)
    (define/public (get-other-altgr-key-code) #f)
    (define/public (get-other-shift-altgr-key-code) #f)
    (define/public (get-other-caps-key-code) #f)
    (define/public (get-x) 0)
    (define/public (get-y) 0)))

(define mouse-like%
  (class object%
    (init-field type x y mods [left? #f] [button #f])
    (super-new)
    (define/public (get-event-type) type)
    (define/public (get-x) x)
    (define/public (get-y) y)
    (define/public (get-left-down) left?)
    (define/public (button-down? [which 'any])
      (and (memq type '(left-down right-down middle-down))
           (or (eq? which 'any) (eq? (string->symbol (format "~a-down" which)) type))))
    (define/public (button-up? [which 'any])
      (and (memq type '(left-up right-up middle-up))
           (or (eq? which 'any) (eq? (string->symbol (format "~a-up" which)) type))))
    (define/public (dragging?) (and left? (eq? type 'motion)))
    (define/public (moving?) (eq? type 'motion))
    (define/public (leaving?) (eq? type 'leave))
    (define/public (get-meta-down) (mods-has? mods 'meta))
    (define/public (get-control-down) (mods-has? mods 'control))
    (define/public (get-alt-down) (mods-has? mods 'alt))
    (define/public (get-shift-down) (mods-has? mods 'shift))))

;; Rally's key names as racket/gui's key codes.
(define (gui-key-code k)
  (case k
    [(enter) #\return] [(tab) #\tab] [(space) #\space] [(backspace) #\backspace]
    [(page-up) 'prior] [(page-down) 'next]
    [else k]))

(define (rally-key->key-like e)
  (new key-like% [code (gui-key-code (key-event-key e))] [mods (event-mods e)]))

;; ---- the host the core view runs over -----------------------------------------------------------

;; The root an element is in, or #f. Rally has no public element->root yet (rally#65); a root
;; answers 'root through the owner it gives its tree's top element.
(define (root-of el)
  (define o (element-owner (element-root el)))
  (and o (o 'root)))

(define rally-view-host%
  (class object%
    (init [parent #f])                  ; documents pass one; the element is the view's place
    (super-new)
    (define el #f)
    (define/public (set-element! e) (set! el e))
    (define/public (get-element) el)
    (define/public (refresh) (when el (invalidate! el '(paint))))
    (define/public (get-client-size)
      (if el
          ;; whole pixels, as racket/gui's canvas gives them: layout may hand a fractional size
          (let ([b (element-bounds el)])
            (values (max 1 (exact-ceiling (rect-w b))) (max 1 (exact-ceiling (rect-h b)))))
          (values 1 1)))
    (define/public (is-shown?) (and el (root-of el) #t))
    (define/public (focus) (define r (and el (root-of el))) (when r (root-focus! r el)))
    (define/public (has-focus?) (and el (has-state? el 'focused)))
    (define/public (on-char e) (void))
    (define/public (on-event e) (void))
    (define/public (on-focus on?) (void))))

(define text-view-rally%
  (class (text-view-mixin rally-view-host%)
    (super-new)
    ;; set-pointer-cursor! keeps the core's default (nothing): Rally has no pointer cursors yet (rally#64).
    (define/override (input-method-caret-at! x y w h)
      (define el (send this get-element))
      (when el (hash-set! (element-data el) 'caret-rect (rect x y w h))))))

;; ---- the element -------------------------------------------------------------------------------

(define (view-of el) (property el 'view))

(define (on-event el e)
  (define v (view-of el))
  (case (event-type e)
    [(key-down)
     (send v on-char (new key-like% [code (gui-key-code (key-event-key e))] [mods (event-mods e)]))
     #t]
    [(compose)
     (send v composition-changed! (text-event-text e) (text-event-start e) (text-event-length e))
     #t]
    [(commit)
     (send v composition-changed! "" 0 0)
     (unless (string=? (text-event-text e) "") (send v insert-string! (text-event-text e)))
     (send v refresh)
     #t]
    [(wheel)
     (define dy (wheel-event-dy e))
     (define dx (wheel-event-dx e))
     (define code (cond [(< dy 0) 'wheel-down] [(> dy 0) 'wheel-up]
                        [(< dx 0) 'wheel-right] [(> dx 0) 'wheel-left] [else #f]))
     (when code
       (for ([_ (in-range (max 1 (inexact->exact (round (abs (if (zero? dy) dx dy))))))])
         (send v on-char (new key-like% [code code] [mods (event-mods e)]))))
     #t]
    [(pointer-down pointer-up pointer-move)
     (define button (pointer-event-button e))
     (define type
       (case (event-type e)
         [(pointer-down) (if (eq? button 'right) 'right-down 'left-down)]
         [(pointer-up) (if (eq? button 'right) 'right-up 'left-up)]
         [else 'motion]))
     (send v on-event (new mouse-like% [type type] [x (event-x e)] [y (event-y e)] [mods (event-mods e)]
                           [left? (and (has-state? el 'pressed) (not (eq? type 'left-up)))]))
     #t]
    [(focus) (send v on-focus #t) #f]
    [(blur) (send v on-focus #f) #f]
    [else #f]))

(define-element text-view
  #:properties (properties [view #f paint])
  #:content 'view
  #:intrinsic (lambda (el) (size 200 100))
  #:paint (lambda (el g w h) (send (view-of el) paint-on! g))
  #:on-event on-event
  #:focusable? #t
  #:hit (lambda (el x y) #t)
  #:role 'text-input)

(define (text-view-element v #:grow [grow 0])
  (define el (text-view v #:grow grow))
  (send v set-element! el)
  el)
