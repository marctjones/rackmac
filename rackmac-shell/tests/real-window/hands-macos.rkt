#lang racket/base
;; hands.rkt on macOS: AppKit's events, put in the application's queue as the window server puts them there, so that they go the whole way: the
;; menu bar first for a key with Command, then the window, its view and the input method.
(require "only-on-github.rkt" ffi/unsafe ffi/unsafe/objc
         (only-in "../../../rally/rally/main.rkt" call-now)
         (only-in "../../../rally/rally/private/host/native/driver.rkt" native-window-handle)
         (only-in "../../../rally/rally/private/host/cocoa/backend.rkt" window-ns-view window-ns-window)
         (only-in "../../../rally/rally/private/host/cocoa/ffi.rkt" _NSPoint make-NSPoint NSPoint-x NSPoint-y _NSString))
(provide make-hands)

(define NSEvent (objc_lookUpClass "NSEvent"))
(define (application) (tell (objc_lookUpClass "NSApplication") sharedApplication))
(define (post! e) (tellv (application) postEvent: e atStart: #:type _BOOL #f))
(define (now) (/ (current-inexact-monotonic-milliseconds) 1000.0))
(define (flags mods) (for/sum ([m (in-list mods)]) (arithmetic-shift 1 (case m [(shift) 17] [(control) 18] [(alt) 19] [else 20]))))

;; the keys of a US keyboard, by their places on it
(define codes
  (for/hash ([row '(("asdfhgzxcv" . 0) ("bqweryt" . 11) ("123465=97-80]ou[ip" . 18) ("lj'k;\\,/nm." . 37))]
             #:when #t [c (in-string (car row))] [i (in-naturals (cdr row))])
    (values c i)))
(define names (hasheq 'enter '("\r" . 36) 'escape '("\e" . 53) 'tab '("\t" . 48) 'backspace '("\u7F" . 51) 'left '("\uF702" . 123) 'right '("\uF703" . 124)
                      'up '("\uF700" . 126) 'down '("\uF701" . 125) 'home '("\uF729" . 115) 'end '("\uF72B" . 119) 'f6 '("\uF709" . 97)))
(define fn (arithmetic-shift 1 23))   ; as an arrow's event has it
(define (key-events! chars plain code flags)
  (call-now
   (lambda ()
     (define key-window (tell (application) keyWindow))
     (define number (if key-window (tell #:type _long key-window windowNumber) 0))
     (for ([type '(10 11)])
       (post! (tell NSEvent keyEventWithType: #:type _ulong type location: #:type _NSPoint (make-NSPoint 0.0 0.0) modifierFlags: #:type _ulong flags
                    timestamp: #:type _double (now) windowNumber: #:type _long number context: #f characters: #:type _NSString chars
                    charactersIgnoringModifiers: #:type _NSString plain isARepeat: #:type _BOOL #f keyCode: #:type _ushort code))))))
(define (press k mods)
  (cond [(symbol? k)
         (define its (hash-ref names k))
         (key-events! (car its) (car its) (cdr its) (bitwise-ior (flags mods) (if (memq k '(left right up down home end f6)) fn 0)))]
        [else
         (define s (if (memq 'shift mods) (string-upcase k) k))
         (key-events! s s (hash-ref codes (string-ref k 0) 49) (flags mods))]))
(define (text s)
  (for ([c (in-string s)])
    (define one (string c))
    (cond [(eqv? c #\newline) (press 'enter '())]
          [else (key-events! one one (hash-ref codes (char-downcase c) 49) (if (char-upper-case? c) (flags '(shift)) 0))])
    (sleep 0.012)))

(define-values (window x y held) (values #f 0 0 #f))
;; Where the pointer is in the window, as AppKit counts: from below.
(define (its-place) (tell #:type _NSPoint (window-ns-view (native-window-handle window)) convertPoint: #:type _NSPoint (make-NSPoint (exact->inexact x) (exact->inexact y)) toView: #f))
(define (mouse! type clicks mods)
  (call-now
   (lambda ()
     (define h (native-window-handle window))
     (define at (its-place))
     (post! (tell NSEvent mouseEventWithType: #:type _ulong type location: #:type _NSPoint at modifierFlags: #:type _ulong (flags mods)
                  timestamp: #:type _double (now) windowNumber: #:type _long (tell #:type _long (window-ns-window h) windowNumber) context: #f
                  eventNumber: #:type _long 0 clickCount: #:type _long clicks pressure: #:type _float (if held 1.0 0.0))))))
(define (point w its-x its-y)
  (set!-values (window x y) (values w its-x its-y))
  (mouse! (if held 6 5) 0 '()))
(define (button which way clicks mods)
  (set! held (eq? way 'down))
  (mouse! (case which [(left) (if held 1 2)] [else (if held 3 4)]) clicks mods))

(define graphics (ffi-lib "/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics"))
(define scroll-event (get-ffi-obj "CGEventCreateScrollWheelEvent2" graphics (_fun _pointer _uint32 _uint32 _int32 _int32 _int32 -> _pointer)))
(define CGEventSetLocation (get-ffi-obj "CGEventSetLocation" graphics (_fun _pointer _NSPoint -> _void)))
(define CGMainDisplayID (get-ffi-obj "CGMainDisplayID" graphics (_fun -> _uint32)))
(define CGDisplayPixelsHigh (get-ffi-obj "CGDisplayPixelsHigh" graphics (_fun _uint32 -> _size)))
;; Given to the view, since an event that is made of a scroll knows no window. Its place on the screen, counted from above, is then taken for one in
;; the window, counted from below, so it is given that.
(define (wheel notches)
  (call-now
   (lambda ()
     (define e (scroll-event #f 1 1 (* -3 notches) 0 0))
     (define at (its-place))
     (CGEventSetLocation e (make-NSPoint (NSPoint-x at) (- (CGDisplayPixelsHigh (CGMainDisplayID)) (NSPoint-y at))))
     (tellv (window-ns-view (native-window-handle window)) scrollWheel: (tell NSEvent eventWithCGEvent: #:type _pointer e)))))
(define (make-hands) (vector press text point button wheel void (lambda _ (error 'hands "a drag from another program is not made here"))))
