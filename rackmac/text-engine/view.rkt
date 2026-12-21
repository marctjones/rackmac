#lang racket/base
;; The new engine's view on a racket/gui canvas: view-core.rkt's view (everything but the window
;; system) on a canvas%, with the canvas's cursor, the modifier keys polled from racket/gui, and an
;; input method's composition shown inline (rally/host/gui/input-method.rkt).
(require racket/class racket/gui/base "view-core.rkt" "../../rally/gfx.rkt"
         "../../rally/host/gui/input-method.rkt")
(provide (all-from-out "view-core.rkt") text-view%)

(define text-view%
  (class (text-view-mixin canvas%)
    (inherit-field fixed-size)
    (define cursors (make-hasheq))   ; before super-new: the core shows its cursor as it starts
    (super-new [style '(no-autoclear)])
    (define/override (set-pointer-cursor! sym)
      (send this set-cursor (hash-ref! cursors sym (lambda () (make-object cursor% sym)))))
    (define/override (held-modifiers)
      (define-values (pt ms) (get-current-mouse-state))
      (append (if (memq 'meta ms) '(command) '()) (if (memq 'control ms) '(control) '())
              (if (memq 'shift ms) '(shift) '()) (if (memq 'alt ms) '(option) '())))
    (define/override (discard-input-method!) (discard-composition! this))
    (define/override (input-method-caret-at! x y w h) (input-method-caret! this x y w h))
    (define/override (on-paint) (send this paint-on! (canvas-gfx this)))
    (unless fixed-size (attach-input-method! this this))))

(default-text-view-class! text-view%)
