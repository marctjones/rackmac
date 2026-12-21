#lang racket/base
;; The main window's chrome as the window shell gives it: the toolbar row and full screen. GUI-free:
;; the shell installs itself (frame.rkt on racket/gui until that path is deleted; rally-app.rkt on
;; Rally), so the View commands (ext/base/commands.rkt) name no window system. With no shell, neither
;; is offered.
(require racket/contract/base)

(struct window-shell (toolbar-shown? set-toolbar-shown! full-screen? set-full-screen!))

(provide (contract-out
          [struct window-shell ([toolbar-shown? (-> boolean?)]
                                [set-toolbar-shown! (-> boolean? any)]
                                [full-screen? (-> boolean?)]
                                [set-full-screen! (-> boolean? any)])]
          [set-window-shell! (-> (or/c window-shell? #f) void?)]
          [has-window-shell? (-> boolean?)]
          [toolbar-shown? (-> boolean?)]
          [set-toolbar-shown! (-> boolean? void?)]
          [full-screen? (-> boolean?)]
          [set-full-screen! (-> boolean? void?)]))

(define the-shell #f)
(define (set-window-shell! s) (set! the-shell s))
(define (has-window-shell?) (and the-shell #t))

(define (toolbar-shown?) (and the-shell ((window-shell-toolbar-shown? the-shell)) #t))
(define (set-toolbar-shown! on?) (when the-shell ((window-shell-set-toolbar-shown! the-shell) on?)) (void))
(define (full-screen?) (and the-shell ((window-shell-full-screen? the-shell)) #t))
(define (set-full-screen! on?) (when the-shell ((window-shell-set-full-screen! the-shell) on?)) (void))
