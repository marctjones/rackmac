#lang racket/base
;; hands.rkt on X11, by xdotool, whose keys and pointer the X server cannot tell from a real keyboard's and mouse's.
(require "only-on-github.rkt" racket/math racket/port racket/string racket/system
         (only-in "../../../rally/rally/main.rkt" call-now window-root)
         (only-in "../../../rally/rally/test.rkt" root-height root-width))
(provide make-hands)

(define xdotool (or (find-executable-path "xdotool") (error 'hands "xdotool is not installed")))
(define (x! . args) (unless (apply system* xdotool args) (error 'hands "xdotool ~a failed" (string-join args))))
(define (ask . args) (string-trim (with-output-to-string (lambda () (apply system* xdotool args)))))
(define (n->s v) (number->string (exact-round v)))

;; Where the content of w begins on the screen. Its window of X is the active one when it comes to the front, and later may lie behind another
;; program's or a question's. GTK's own title bar, where it draws one, is above
;; the content, and what else the window of X has is the same on each side. xwininfo says where that is also when a window manager framed it;
;; xdotool does not.
(define xwininfo (or (find-executable-path "xwininfo") (error 'hands "xwininfo is not installed")))
;; What xwininfo says of a window, by name.
(define (measured . which)
  (define said (with-output-to-string (lambda () (apply system* xwininfo which))))
  (lambda (name) (string->number (cadr (or (regexp-match (string-append name ": +(-?[0-9]+)") said) (error 'hands "no ~a in ~a" name said))))))
;; By so much to the right of the middle of another program's window.
(define (point-in-other title right)
  (define its (measured "-name" title))
  (x! "mousemove" (n->s (+ (its "Absolute upper-left X") (/ (its "Width") 2) right)) (n->s (+ (its "Absolute upper-left Y") (/ (its "Height") 2)))))
(define ids (make-weak-hasheq))
(define (front! w) (hash-set! ids w (ask "getactivewindow")))
(define (origin w)
  (define-values (width height) (call-now (lambda () (values (root-width (window-root w)) (root-height (window-root w))))))
  (define its (measured "-id" (hash-ref ids w)))
  (define side (/ (- (its "Width") width) 2))
  (values (+ (its "Absolute upper-left X") side) (+ (its "Absolute upper-left Y") (- (its "Height") height side))))

(define names (hasheq 'enter "Return" 'escape "Escape" 'tab "Tab" 'backspace "BackSpace" 'left "Left" 'right "Right" 'up "Up" 'down "Down" 'home "Home" 'end "End" 'f6 "F6"))
(define signs (hash "." "period" "," "comma" "=" "equal" "-" "minus" "/" "slash" " " "space"))
(define mod-names (hasheq 'command "ctrl" 'control "ctrl" 'shift "shift" 'alt "alt"))
(define (key-of k) (if (symbol? k) (hash-ref names k) (hash-ref signs k k)))
(define (press k mods) (x! "key" (string-join (append (map (lambda (m) (hash-ref mod-names m)) mods) (list (key-of k))) "+")))
;; The letters that the scenes type and the US keyboard lacks, by X's names, each on a key that has none. They get them before Rackmac starts and
;; keep them. Left to itself, xdotool lends a letter one spare key and takes it back at once; a program that looks late gets the press, but of a
;; key that says nothing (rackmac #1007).
(define letters (hash #\u00E9 "eacute" #\u00EF "idiaeresis" #\u20AC "EuroSign"))
(define xmodmap (or (find-executable-path "xmodmap") (error 'hands "xmodmap is not installed")))
(define (give-keys!)
  (define keys (with-output-to-string (lambda () (system* xmodmap "-pke"))))
  (define without (for/list ([name (in-hash-values letters)] #:unless (regexp-match? (pregexp (string-append "\\b" name "\\b")) keys)) name))   ; an earlier scene gave the others theirs
  (define spare (regexp-match* #px"(?m:^keycode +([0-9]+) = *$)" keys #:match-select cadr))
  (when (< (length spare) (length without)) (error 'hands "the keyboard has no spare keys for ~a" without))
  (for ([name (in-list without)] [code (in-list spare)]) (unless (system* xmodmap "-e" (format "keycode ~a = ~a" code name)) (error 'hands "no key for ~a" name))))
(define (text s)
  (for ([c (in-string s)] #:unless (or (char<=? #\space c #\~) (hash-has-key? letters c)))
    (error 'hands "~s has no key: name it in letters" c))
  (x! "type" "--delay" "12" "--" s))
(define (point w x y) (define-values (left top) (origin w)) (x! "mousemove" (n->s (+ left x)) (n->s (+ top y))))
(define (button which way _clicks mods)
  (when (eq? way 'down) (for ([m (in-list mods)]) (x! "keydown" (hash-ref mod-names m))))
  (x! (if (eq? way 'down) "mousedown" "mouseup") (if (eq? which 'left) "1" "3"))
  (when (eq? way 'up) (for ([m (in-list mods)]) (x! "keyup" (hash-ref mod-names m)))))
(define (wheel notches) (for ([_ (in-range (abs notches))]) (x! "click" (if (positive? notches) "5" "4"))))
(define (make-hands) (give-keys!) (vector press text point button wheel front! point-in-other))
