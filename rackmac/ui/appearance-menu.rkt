#lang racket/base
;; View > Editor Theme on racket/gui: a submenu of the three choices. Moved unchanged out of
;; appearance.rkt so the theme logic loads without racket/gui; it goes with the rest of the racket/gui
;; path (frame.rkt), and the app on Rally offers the choice through its own menus.
(require racket/class racket/gui/base "../settings.rkt" "../frame.rkt"
         (only-in "../appearance.rkt" editor-theme-choices))

;; View > Editor Theme ▸ System / Light / Dark, the current choice checked.
(define (populate! m)
  (define current (setting-ref 'editor-theme))
  (for ([choice+label (in-list editor-theme-choices)])
    (define choice (car choice+label))
    (new checkable-menu-item% [label (cdr choice+label)] [parent m] [checked (eq? choice current)]
         [callback (lambda (i e) (setting-set! 'editor-theme choice))])))

(register-submenu! "Editor Theme" #:menu "View" #:menu-order 30 #:eager? #t populate!)   ; reachable with no document, by VoiceOver too
