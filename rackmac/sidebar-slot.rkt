#lang racket/base
;; The window's left-hand side panel (rackmac#774, #782): one slot, beside the documents, that a feature
;; fills with a Rally element (the Library's sidebar) and the window shell places as the first pane of a
;; split (rally-app.rkt). GUI-free: the feature and the shell meet here, so the shell never requires the
;; feature, and the feature never requires the window.
;;
;;   (register-sidebar! build #:focus-target t #:width w #:on-resize f)
;;       build: (-> element), called once, when the shell first asks; t: (-> element or #f), the
;;       element that takes the keyboard when the sidebar is focused. Unloading the registering
;;       extension takes the registration away.
;;   (set-sidebar-shell! #:focus f)       the shell's way to give an element the keyboard
;;   (sidebar-pane) -> element or #f      the shell's pane: the built element, shown while sidebar-shown?
;;   (sidebar-shown?) (set-sidebar-shown! on?) (sidebar-shown-signal)
;;   (focus-sidebar!)                     the keyboard to the sidebar, when one is registered
;;   (sidebar-width) (sidebar-resized! w) the pane's width, and what the shell reports when it is dragged
(require racket/contract/base
         (only-in "../rally/element.rkt" element?)
         (only-in "../rally/layout.rkt" column)
         (only-in "../rally/signal.rkt" signal signal-ref signal-set! signal? computed)
         (only-in "owner.rkt" register-undo! current-extension call-as-extension))
(provide
 (contract-out
  [register-sidebar! (->* ((-> element?))
                          (#:focus-target (-> (or/c #f element?)) #:width exact-positive-integer?
                           #:on-resize (-> exact-nonnegative-integer? any))
                          void?)]
  [set-sidebar-shell! (-> #:focus (-> element? any) void?)]
  [sidebar-registered? (-> boolean?)]
  [sidebar-pane (-> (or/c #f element?))]
  [sidebar-shown? (-> boolean?)]
  [set-sidebar-shown! (-> any/c void?)]
  [sidebar-shown-signal (-> signal?)]
  [focus-sidebar! (-> void?)]
  [sidebar-width (-> exact-positive-integer?)]
  [sidebar-resized! (-> exact-nonnegative-integer? void?)]))

;; One registration: how to build the element, what takes the keyboard, its width and who hears a resize.
;; owner: the extension that registered it (current while it loaded), or #f.
(struct registration (owner build focus-target width on-resize))
;; The pane is built when the shell first asks, after the load: it is built as its owner's work, so what the
;; build registers (the hooks a sidebar listens to) is undone when that extension unloads (#830).
(define (build-as-owner r) (call-as-extension (registration-owner r) (registration-build r)))

;; The shell's focus: with none (no window yet, a test), focusing does nothing.
(define shell-focus void)
(define (set-sidebar-shell! #:focus focus) (set! shell-focus focus) (void))

(define current-registration #f)
(define built #f)            ; the pane made from current-registration, once the shell asked
(define shown (signal #f #:name 'sidebar-shown))

(define (register-sidebar! build #:focus-target [focus-target (lambda () #f)] #:width [width 240]
                           #:on-resize [on-resize void])
  (define r (registration (current-extension) build focus-target width on-resize))
  (set! current-registration r)
  (set! built #f)
  (register-undo! 'sidebar
                  (lambda ()
                    (when (eq? current-registration r)
                      (set! current-registration #f)
                      (set! built #f)
                      (signal-set! shown #f))))
  (void))

(define (sidebar-registered?) (and current-registration #t))

(define (sidebar-pane)
  (cond
    [built built]
    [current-registration
     (set! built (column #:visible? shown (build-as-owner current-registration)))
     built]
    [else #f]))

(define (sidebar-shown?) (and (signal-ref shown) current-registration #t))
(define (set-sidebar-shown! on?) (signal-set! shown (and on? #t)) (void))
(define read-only-shown (computed (lambda () (signal-ref shown))))
(define (sidebar-shown-signal) read-only-shown)

(define (focus-sidebar!)
  (define t (and current-registration ((registration-focus-target current-registration))))
  (when t (shell-focus t))
  (void))

(define (sidebar-width)
  (if current-registration (registration-width current-registration) 240))
(define (sidebar-resized! w)
  (when current-registration ((registration-on-resize current-registration) w))
  (void))

(module+ test
  (require rackunit (only-in "../rally/elements/text.rkt" text))
  (check-false (sidebar-pane) "nothing registered: no pane")
  (define focused 0)
  (define widths '())
  (define target (text "Find"))
  (set-sidebar-shell! #:focus (lambda (el) (when (eq? el target) (set! focused (add1 focused)))))
  (register-sidebar! (lambda () (text "Library")) #:focus-target (lambda () target)
                     #:width 300 #:on-resize (lambda (w) (set! widths (cons w widths))))
  (define p (sidebar-pane))
  (check-pred element? p)
  (check-eq? (sidebar-pane) p "built once")
  (check-false (sidebar-shown?))
  (set-sidebar-shown! #t)
  (check-true (sidebar-shown?))
  (check-true (signal-ref (sidebar-shown-signal)))
  (focus-sidebar!)
  (check-equal? focused 1)
  (check-equal? (sidebar-width) 300)
  (sidebar-resized! 280)
  (check-equal? widths '(280)))
