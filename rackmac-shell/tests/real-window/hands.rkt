#lang racket/base
;; Somebody's hands on the keyboard and the mouse, as each system makes their events: AppKit's own events in the application's queue on macOS,
;; SendInput on Windows, xdotool on X11. Places are in points, from the top left of the window's content.
;;
;;   (key! "s" #:mods '(command shift))   a character as the US keyboard has it, or a name: 'enter 'escape 'tab 'backspace 'left 'right 'up
;;                                        'down 'home 'end 'f6. 'command is Control but on macOS.
;;   (type! "words")
;;   (click! w x y #:clicks 2 #:button 'right #:mods '(shift))   (drag! w x0 y0 x1 y1)   (wheel! w x y notches)   down is above 0
;;   (front! w)   puts away what covers it: a person starts Rackmac from the desktop, but GitHub's Windows starts it behind a console
(require "only-on-github.rkt" racket/contract/base racket/match)
(define name/c (or/c 'enter 'escape 'tab 'backspace 'left 'right 'up 'down 'home 'end 'f6))
(define mods/c (listof (or/c 'command 'shift 'alt)))
(provide
 (contract-out
  [front! (-> window? void?)]
  [key! (->* ((or/c name/c (and/c string? (lambda (s) (= (string-length s) 1))))) (#:mods mods/c) void?)]
  [type! (-> string? void?)]
  [click! (->* (window? real? real?) (#:clicks exact-positive-integer? #:button (or/c 'left 'right) #:mods mods/c) void?)]
  [drag! (-> window? real? real? real? real? void?)]
  [wheel! (-> window? real? real? exact-integer? void?)]))
(require (only-in "../../../rally/rally/main.rkt" window?) racket/lazy-require)
(lazy-require ["hands-macos.rkt" ([make-hands mac-hands])] ["hands-windows.rkt" ([make-hands windows-hands])] ["hands-linux.rkt" ([make-hands linux-hands])])

;; press: a key and its modifiers, down and up; text: characters one after the other; point: moves the pointer there; button: (button 'left 'down
;; clicks mods) where the pointer is; wheel: notches where it is.
(define-values (press text point button wheel front!)
  (match (case (system-type 'os) [(macosx) (mac-hands)] [(windows) (windows-hands)] [else (linux-hands)])
    [(vector a b c d e f) (values a b c d e f)]))

(define (moment) (sleep 0.05))
(define (key! k #:mods [mods '()]) (press k mods) (moment))
(define (type! s) (text s) (moment))
(define (click! w x y #:clicks [clicks 1] #:button [which 'left] #:mods [mods '()])
  (point w x y)
  (moment)
  (for ([n (in-range 1 (add1 clicks))])
    (button which 'down n mods)
    (sleep 0.02)
    (button which 'up n mods)
    (sleep 0.02))
  (moment))
;; In steps, as a hand does it, and with a rest before the button is let go.
(define (drag! w x0 y0 x1 y1)
  (point w x0 y0) (moment)
  (button 'left 'down 1 '()) (moment)
  (for ([i (in-range 1 13)])
    (define (part a b) (+ a (* (/ i 12) (- b a))))
    (point w (part x0 x1) (part y0 y1))
    (sleep 0.03))
  (sleep 0.3)
  (button 'left 'up 1 '())
  (moment))
(define (wheel! w x y notches) (point w x y) (moment) (wheel notches) (moment))
