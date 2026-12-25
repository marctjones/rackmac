#lang racket/base
;; hands.rkt on X11, by xdotool, whose keys and pointer the X server cannot tell from a real keyboard's and mouse's.
(require "only-on-github.rkt" racket/math racket/port racket/string racket/system
         (only-in "../../../rally/rally/main.rkt" call-now window-root) (only-in "../../../rally/rally/private/host/native/driver.rkt" native-window-title)
         (only-in "../../../rally/rally/test.rkt" root-height root-width))
(provide make-hands)

(define xdotool (or (find-executable-path "xdotool") (error 'hands "xdotool is not installed")))
(define (x! . args) (unless (apply system* xdotool args) (error 'hands "xdotool ~a failed" (string-join args))))
(define (ask . args) (string-trim (with-output-to-string (lambda () (apply system* xdotool args)))))
(define (n->s v) (number->string (exact-round v)))

;; Where the content of w begins on the screen. The window of X has GTK's title bar above the content, and what else it has is the same on each side.
(define (origin w)
  (define-values (title width height)
    (call-now (lambda () (values (native-window-title w) (root-width (window-root w)) (root-height (window-root w))))))
  (define id (car (reverse (string-split (ask "search" "--onlyvisible" "--name" (string-append "^" (regexp-quote title) "$"))))))
  (define said (ask "getwindowgeometry" "--shell" id))
  (define (its name) (string->number (cadr (regexp-match (string-append name "=(-?[0-9]+)") said))))
  (define side (/ (- (its "WIDTH") width) 2))
  (values (+ (its "X") side) (+ (its "Y") (- (its "HEIGHT") height side))))

(define names (hasheq 'enter "Return" 'escape "Escape" 'tab "Tab" 'backspace "BackSpace" 'left "Left" 'right "Right" 'up "Up" 'down "Down" 'home "Home" 'end "End" 'f6 "F6"))
(define signs (hash "." "period" "," "comma" "=" "equal" "-" "minus" "/" "slash" " " "space"))
(define mod-names (hasheq 'command "ctrl" 'shift "shift" 'alt "alt"))
(define (key-of k) (if (symbol? k) (hash-ref names k) (hash-ref signs k k)))
(define (press k mods) (x! "key" (string-join (append (map (lambda (m) (hash-ref mod-names m)) mods) (list (key-of k))) "+")))
(define (text s) (x! "type" "--delay" "12" "--" s))
(define (point w x y) (define-values (left top) (origin w)) (x! "mousemove" (n->s (+ left x)) (n->s (+ top y))))
(define (button which way _clicks mods)
  (when (eq? way 'down) (for ([m (in-list mods)]) (x! "keydown" (hash-ref mod-names m))))
  (x! (if (eq? way 'down) "mousedown" "mouseup") (if (eq? which 'left) "1" "3"))
  (when (eq? way 'up) (for ([m (in-list mods)]) (x! "keyup" (hash-ref mod-names m)))))
(define (wheel notches) (for ([_ (in-range (abs notches))]) (x! "click" (if (positive? notches) "5" "4"))))
(define (make-hands) (vector press text point button wheel))
