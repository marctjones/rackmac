#lang racket/base
;; SVG drawings (docs/SVG.md): what is drawn of small files that are written here, by the colours at some places, and drawings as the person has them, opened
;; and in a note. The window is not on the screen.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/string net/base64
         (only-in "../../rally/rally/main.rkt" window-content window-root)
         (only-in "../../rally/rally/draw.rkt" fill-rect! picture-pixels rect-h rect-w rect-x rect-y render-picture write-picture)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds element-descendants property)
         (only-in "../../rally/rally/test.rkt" find-all root-width window-run-frame!)
         (only-in "../../rally/rally/private/drawing/drawing-backend.rkt" drawing-backend-read-frame frame-backend)
         (only-in "../../rally/rally/private/host/native/driver.rkt" native-window-frame)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../pictures.rkt" (only-in "../shown-picture.rkt" read-shown shown-picture-drawing shown-picture-levels) "../text-picture.rkt" "../window.rkt" "../workspace.rkt")

(define (svg #:attrs [attrs "viewBox='0 0 100 100'"] . inside)
  (string->bytes/utf-8 (string-append "<svg xmlns='http://www.w3.org/2000/svg' " attrs ">" (string-append* inside) "</svg>")))
;; What is drawn, times as large: the colour at a place, in the drawing's units.
(define (drawn bytes #:times [times 2])
  (define p (read-shown bytes))
  (define-values (w h) (values (* times (shown-picture-width p)) (* times (shown-picture-height p))))
  (define-values (wide _high pixels) (picture-pixels (render-picture w h (lambda (g) (fill-rect! g "#ffffff" 0 0 w h) (draw-shown! g p 0 0 w h)))))
  (lambda (x y) (for/list ([i 3]) (bytes-ref pixels (+ i (* 4 (+ (exact (* times x)) (* (exact (* times y)) wide))))))))
(define (exact v) (inexact->exact (floor v)))
(define (at . inside) (drawn (apply svg inside)))
(define-check (check-color look x y color)
  (define its (look x y))
  (unless (for/and ([a its] [b color]) (< (abs (- a b)) 14)) (fail-check (format "at ~a, ~a: ~a and not ~a" x y its color))))
(define white '(255 255 255))
(define red '(255 0 0))
(define blue '(0 0 255))

(test-case "fills, lines, and what is half seen through"
  (define look (at "<rect x='10' y='10' width='30' height='30' fill='red'/><path d='M60 20H90' stroke='blue' stroke-width='10'/><circle cx='30' cy='70' r='20' fill='#000' opacity='.5'/>"
                   "<g opacity='.5'><rect x='60' y='60' width='20' height='20' fill='red'/><rect x='70' y='60' width='20' height='20' fill='blue'/></g>"))
  (check-color look 25 25 red)
  (check-color look 45 25 white)
  (check-color look 75 17 blue)
  (check-color look 30 70 '(128 128 128))
  (check-color look 75 70 '(128 128 255)))

(define stops "<stop offset='0' stop-color='red'/><stop offset='1' stop-color='blue'/>")
(test-case "a gradient goes the way that the file says, whatever the shape"
  (define slanted (at "<linearGradient id='g' gradientUnits='userSpaceOnUse' x1='40' y1='0' x2='60' y2='20'>" stops "</linearGradient><rect y='0' width='100' height='40' fill='url(#g)'/>"))
  (check-color slanted 20 2 red)
  (check-color slanted 90 20 blue)
  (check-color slanted 50 10 '(128 0 128))
  (check-color slanted 40 20 '(128 0 128))       ; where the colour is the same, across the way
  (check-color slanted 57 3 '(128 0 128))
  (define again (at "<linearGradient id='g' gradientUnits='userSpaceOnUse' x1='0' y1='0' x2='20' y2='0' spreadMethod='reflect'>" stops "</linearGradient><rect width='100' height='40' fill='url(#g)'/>"))
  (check-color again 40.5 10 red)
  (check-color again 60.5 10 blue)
  (for ([y2 '(0.01 0.2)])         ; nearly level, and then many times as wide as what shows
    (define leaning (at (format "<linearGradient id='g' gradientUnits='userSpaceOnUse' x1='50' y1='0' x2='30' y2='~a' spreadMethod='reflect'>" y2) stops "</linearGradient><rect width='100' height='4' fill='url(#g)'/>"))
    (check-color leaning 50 1 red)
    (check-color leaning 70 1 blue)
    (check-color leaning 10 1 red))
  (define oval (at "<radialGradient id='g'>" stops "</radialGradient><rect y='30' width='100' height='40' fill='url(#g)'/>"))
  (check-color oval 50 50 red)
  (check-color oval 75 50 '(128 0 128))
  (check-color oval 50 60 '(128 0 128)))

(test-case "cut to a shape, and masked"
  (define cut (at "<clipPath id='c'><circle cx='50' cy='50' r='30'/></clipPath><rect width='100' height='100' fill='red' clip-path='url(#c)'/>"))
  (check-color cut 50 50 red)
  (check-color cut 25 25 white)
  (define masked (at "<mask id='m'><rect width='50' height='100' fill='white'/><rect x='50' width='25' height='100' fill='#808080'/></mask><rect width='100' height='100' fill='red' mask='url(#m)'/>"))
  (check-color masked 25 50 red)
  (check-color masked 60 50 '(255 127 127))
  (check-color masked 90 50 white))

;; How much of a box is dark.
(define (dark look l t r b) (for*/sum ([x (in-range l r 1/2)] [y (in-range t b 1/2)]) (if (< (apply + (look x y)) 380) 1 0)))
(test-case "shadows, blur and mixed colors"
  (define look (at "<filter id='f' x='-1' y='-1' width='3' height='3' color-interpolation-filters='sRGB'><feOffset in='SourceAlpha' dx='20'/><feGaussianBlur stdDeviation='1'/><feMerge><feMergeNode/><feMergeNode in='SourceGraphic'/></feMerge></filter>"
                   "<rect x='10' y='10' width='15' height='15' fill='red' filter='url(#f)'/><filter id='b' x='-1' y='-1' width='3' height='3'><feGaussianBlur stdDeviation='5'/></filter><rect x='60' y='0' width='40' height='40' fill='blue' filter='url(#b)'/>"
                   "<rect y='50' width='30' height='40' fill='#ff0'/><rect x='20' y='50' width='30' height='40' fill='#0ff' style='mix-blend-mode:multiply'/>"))
  (check-color look 17 17 red)
  (check-color look 37 17 '(0 0 0))
  (check-color look 28 17 '(255 255 255))
  (check-color look 80 20 blue)
  (check-color look 60 20 '(128 128 255))      ; half of it at its edge
  (check-color look 10 70 '(255 255 0))
  (check-color look 25 70 '(0 255 0))
  (check-color look 45 70 '(0 255 255)))

(test-case "a shape made larger and smaller, turned colors, and light that is left out"
  (for ([by '(1 3 7 16)])
    (define look (at (format "<filter id='m' x='-1' y='-1' width='3' height='3'><feMorphology operator='dilate' radius='~a 1'/></filter><rect x='40' y='20' width='20' height='20' fill='red' filter='url(#m)'/>" by)
                     (format "<filter id='l' x='-1' y='-1' width='3' height='3'><feMorphology radius='~a 1'/></filter><rect x='30' y='55' width='40' height='30' fill='blue' filter='url(#l)'/>" by)))
    (for ([x (list (- 41 by) 50 (+ 58 by))]) (check-color look x 30 red))
    (for ([x (list (- 38 by) (+ 61 by))]) (check-color look x 30 white))
    (for ([x (list (+ 31 by) 50 (- 68 by))]) (check-color look x 70 blue))
    (for ([x (list (+ 28 by) (- 71 by))]) (check-color look x 70 white)))
  (define turned (at "<rect width='40' height='40' fill='red' style='filter:hue-rotate(180deg)'/><filter id='h' color-interpolation-filters='sRGB'><feColorMatrix type='hueRotate' values='180'/></filter><rect x='50' width='40' height='40' fill='red' filter='url(#h)'/>"))
  (check-color turned 20 20 '(0 109 109))
  (check-color turned 70 20 '(0 109 109))
  (define lit (at "<filter id='s' x='-1' y='-1' width='3' height='3'><feOffset in='SourceAlpha' dx='30' result='o'/><feSpecularLighting in='o' result='sp'><fePointLight x='1' y='1' z='9'/></feSpecularLighting><feComposite in='SourceGraphic' in2='sp' operator='arithmetic' k2='1' k3='1' result='lit'/><feMerge><feMergeNode in='o'/><feMergeNode in='lit'/></feMerge></filter><rect x='5' y='5' width='20' height='20' fill='red' filter='url(#s)'/>"
                  "<filter id='d'><feDiffuseLighting><fePointLight x='1' y='1' z='9'/></feDiffuseLighting></filter><rect x='5' y='50' width='20' height='20' fill='blue' filter='url(#d)'/>"))
  (check-color lit 15 15 red)
  (check-color lit 45 15 '(0 0 0))
  (check-color lit 15 60 blue)
  (check-color (at "<linearGradient id='g'><stop stop-color='red'/><stop stop-color='blue'/><stop offset='1' stop-color='blue'/></linearGradient><rect width='100' height='100' fill='url(#g)'/>") 2 50 blue))

(test-case "words in a gradient are seen, turned ones too"
  (define words (at "<linearGradient id='g'><stop stop-color='#300'/><stop offset='1' stop-color='#003'/></linearGradient><text y='25' font-size='24' fill='url(#g)'>HHHH</text><text transform='translate(80 95) rotate(-90)' font-size='20' fill='url(#g)'>HHH</text>"))
  (check-true (> (dark words 0 5 60 26) 100))
  (check-true (> (dark words 64 45 81 95) 100)))

(define two (string-append "data:image/png;base64," (bytes->string/latin-1 (base64-encode (write-picture (render-picture 20 20 (lambda (g) (fill-rect! g "#ff0000" 0 0 10 20) (fill-rect! g "#0000ff" 10 0 10 20)))) #""))))
(test-case "a picture in it, level and turned"
  (define level (at "<image href='" two "' x='10' y='10' width='40' height='40'/>"))
  (check-color level 20 30 red)
  (check-color level 40 30 blue)
  (define turned (at "<image href='" two "' width='40' height='40' transform='translate(60 10) rotate(90)'/>"))
  (check-color turned 40 20 red)
  (check-color turned 40 40 blue)
  (check-color turned 70 20 white)
  (define slanted (at "<image href='" two "' width='40' height='40' transform='translate(50 5) rotate(30)'/>"))
  (define shades (remove-duplicates (for/list ([x (in-range 20 85 1/2)]) (second (slanted x 12)))))
  (check-true (for/or ([v shades]) (< 30 v 225)) "its edges are smooth"))

(test-case "an oval gradient that is slanted and starts beside its middle, there and back"
  (define look (at "<radialGradient id='g' gradientUnits='userSpaceOnUse' cx='0' cy='0' r='20' fx='-10' fy='0' gradientTransform='translate(50 50) skewX(45)' spreadMethod='reflect'>" stops
                   "</radialGradient><rect width='100' height='100' fill='url(#g)'/>"))
  (check-color look 40 50 red)
  (check-color look 69.8 50 blue)
  (check-color look 30.2 50 blue)
  (check-color look 69.8 69.8 blue)      ; straight below the middle, and moved by as much to the right
  (check-color look 85 50 '(128 0 128)))     ; half of the way back

(test-case "masks in one another, and more deeply than layers go"
  (define (inside n) (format "<g mask='url(#m)'>~a</g>" (if (zero? n) "<rect width='100' height='100' fill='red'/>" (inside (sub1 n)))))
  (for ([deep '(3 30)])
    (define look (at "<mask id='m'><circle cx='50' cy='50' r='30' fill='white'/></mask>" (inside deep)))
    (check-color look 50 50 red)
    (check-color look 25 25 white)))

(test-case "a picture that is turned is cut to its place too"
  (define look (at "<image href='" two "' width='40' height='20' preserveAspectRatio='xMidYMid slice' transform='translate(60 10) rotate(90)'/>"))
  (check-color look 50 20 red)
  (check-color look 50 40 blue)
  (check-color look 35 30 white)
  (check-color look 65 30 white))

;; Pictures that say they are far too large, or are cut off.
(test-case "a picture in it that cannot be read is said"
  (define bad (read-shown (svg "<rect width='50' height='50' fill='red'/><image width='9' height='9' href='data:image/png;base64,iVBORw0KGgo='/>")))
  (check-equal? (shown-picture-missing bad) '("pictures that are too large or damaged"))
  (check-equal? (shown-picture-missing (read-shown (svg "<rect width='50' height='50'/>"))) '()))

(test-case "of very many masks and layers, none is left out"
  (define look (at "<mask id='m'><rect width='100' height='100' fill='white'/></mask>" (string-append* (for/list ([i 40]) (format "<g mask='url(#m)'><rect x='~a' width='100' height='100' fill='~a'/></g>" (* 2 i) (if (= i 39) "blue" "red"))))
                   (string-append* (make-list 40 "<g opacity='.99'>")) "<rect y='90' width='50' height='10'/>" (string-append* (make-list 40 "</g>"))))
  (check-color look 95 50 blue)
  (check-true (< (first (look 20 95)) 128)))

(test-case "words stand where the file says, turned ones too"
  (define words (at "<text x='50' y='30' font-size='20' text-anchor='end'>HHH</text><text transform='translate(80 95) rotate(-90)' font-size='20'>HHH</text>"))
  (check-true (> (dark words 5 15 50 31) 100))
  (check-equal? (dark words 52 5 65 60) 0)
  (check-equal? (dark words 0 32 50 100) 0)
  (check-true (> (dark words 64 45 81 95) 100))
  (check-equal? (dark words 82 0 100 100) 0))

(test-case "it is sharp at every size"
  (define look (drawn (svg #:attrs "width='10' height='10'" "<rect x='2' y='2' width='6' height='6'/>") #:times 100))
  (check-color look 1.98 5 white)
  (check-color look 2.01 5 '(0 0 0))
  (check-color look 7.98 5 '(0 0 0)))

(test-case "one with very much in it is kept as pixels"
  (define busy (read-shown (svg "<path d='M0 0" (string-append* (for/list ([i 70000]) (format "L~a ~a" (modulo (* i 7) 100) (modulo (* i 13) 100)))) "z'/>")))
  (check-false (shown-picture-drawing busy))
  (check-true (> (vector-length (shown-picture-levels busy)) 1))
  (check-equal? (list (shown-picture-width busy) (shown-picture-height busy)) '(100 100)))

;; ---- in the app -------------------------------------------------------------------------------------

(define (failures) (for/list ([r (in-list (recent-reports 100))] #:unless (eq? (report-level r) (quote slow))) (report-message r)))
(define failures-before (failures))
(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell))
(define logo (svg #:attrs "width='40' height='20'" "<rect width='40' height='20' fill='red'/><script>alert(1)</script>"))
(define (computed view key) (until key (lambda () (hash-ref (document-record-derived (view-record (current-workspace) view)) key #f))))

(test-case "a Windows drawing is drawn, and opens as a picture that is only looked at"
  (define (n2 . ns) (apply bytes-append (for/list ([n (in-list ns)]) (integer->integer-bytes n 2 #f #f))))
  (define (step what . ns) (bytes-append (integer->integer-bytes (+ 3 (length ns)) 4 #f #f) (n2 what) (apply n2 ns)))
  (define red-half          ; a window of 100 by 100, a red brush, no pen, and a box on the left
    (bytes-append (n2 1 9 #x300 0 0 2 0 0 0) (step #x20B 0 0) (step #x20C 100 100) (step #x2FC 0 255 0 0) (step #x12D 0) (step #x2FA 5 0 0 0 0) (step #x12D 1) (step #x41B 100 50 0 0) (step 0)))
  (define look (drawn red-half))
  (check-color look 25 50 '(255 0 0))
  (check-color look 75 50 white)
  (define view (open-file! (put! "half.wmf" red-half)))
  (check-true (shown-picture? (second (computed view 'picture-shown))))
  (check-false (picture-writable? red-half))
  (close-all!))

(test-case "a drawing opens as a picture, says what does not show, and is not cropped"
  (define view (open-file! (put! "Logo.svg" logo)))
  (check-true (shown-picture? (second (computed view 'picture-shown))))
  (frame!)
  (define (picture-view? e) (with-handlers ([exn:fail? (lambda (_) #f)]) (property e 'picture-zoom) #t))
  (define el (first (until "the picture" (lambda () (frame!) (let ([all (filter picture-view? (element-descendants (window-content shell)))]) (and (pair? all) all))))))
  (check-true (pair? (find-all shell #:name #rx"40 . 20 pixels[.] Not shown: scripts")))
  (check-equal? (property el 'picture-zoom) 'fit)
  (check-not-equal? (run! view 'crop-picture) 'done)
  (check-equal? (run! view 'zoom-in) 'done)
  (check-false (unsaved? view))
  (check-equal? (file->bytes (file "Logo.svg")) logo)
  (close-all!))

(test-case "the pane is filled, since a drawing is sharp at any size"
  (define view (open-file! (put! "fill.svg" logo)))
  (define (picture-view? e) (with-handlers ([exn:fail? (lambda (_) #f)]) (property e 'picture-zoom) #t))
  (define el (first (until "the picture" (lambda () (frame!) (let ([all (filter picture-view? (element-descendants (window-content shell)))]) (and (pair? all) all))))))
  (frame!)
  (define b (element-absolute-bounds el))
  (define frame (native-window-frame shell))
  (define-values (wide _high pixels) (picture-pixels ((drawing-backend-read-frame (frame-backend frame)) frame)))
  (define k (/ wide (root-width (window-root shell))))
  (define x (inexact->exact (floor (* k (+ (rect-x b) (/ (rect-w b) 2))))))
  (define y (inexact->exact (floor (* k (+ (rect-y b) (/ (rect-h b) 2))))))
  (check-equal? (for/list ([i 3]) (bytes-ref pixels (+ i (* 4 (+ x (* y wide)))))) red)
  (close-all!))

(test-case "one with very much in it opens too, its words as well"
  (define view (open-file! (put! "busy.svg" (svg "<radialGradient id='g'>" stops "</radialGradient><text y='90' font-size='40'>HHHH</text>"
                                                  (string-append* (make-list 8 "<rect width='100' height='40' fill='url(#g)' style='mix-blend-mode:multiply'/>"))))))
  (define shown (second (computed view 'picture-shown)))
  (check-true (shown-picture? shown))
  (check-false (shown-picture-drawing shown))
  (define-values (wide _high pixels) (picture-pixels (vector-ref (shown-picture-levels shown) 0)))
  (check-true (for/or ([x (in-range 0 wide 5)]) (< 0 (bytes-ref pixels (+ 3 (* 4 (+ x (* (quotient (* wide 3) 4) wide))))))) "the words are there")
  (close-all!))

(test-case "a damaged drawing says so"
  (define view (open-file! (put! "bad.svg" "<svg><g></svg>")))
  (check-regexp-match "damaged" (second (computed view 'picture-shown)))
  (close-all!))

(test-case "in a note"
  (void (put! "plan.svg" logo) (put! "bad.svg" "<svg><g></svg>"))
  (void (open-file! (put! "note.md" "Our ![logo](plan.svg) and ![bad](bad.svg)\n")))
  (define states
    (until "the pictures" (lambda ()
                            (frame!)
                            (define all (map picture-in-text-state (filter picture-in-text? (element-descendants (window-content shell)))))
                            (and (= (length all) 2) (not (memq 'waiting all)) all))))
  (check-equal? (first states) '(40 . 20))
  (check-regexp-match "damaged" (second states))
  (close-all!))

(test-case "nothing failed in the background"
  (check-equal? (remove "Crop does not apply here" (failures)) failures-before))      ; which was asked for
