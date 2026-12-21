#lang racket/base
;; View > Editor Theme: System, Light or Dark, the current choice checked. Data for the menu bar
;; (menu-registry.rkt's entries), so the theme logic and its menu load with no window system.
(require "../settings.rkt" "../menu-registry.rkt"
         (only-in "../appearance.rkt" editor-theme-choices))

(define (editor-theme-entries)
  (define current (setting-ref 'editor-theme))
  (for/list ([choice+label (in-list editor-theme-choices)])
    (define choice (car choice+label))
    (menu-entry (cdr choice+label) (lambda () (setting-set! 'editor-theme choice))
                #:checked? (eq? choice current))))

;; Eager: reachable with no document, by VoiceOver too.
(register-submenu! "Editor Theme" #:menu "View" #:menu-order 30 #:eager? #t editor-theme-entries)
