#lang racket/base
;; What is read of an SVG file, on small files written here: values, outlines, styles, words, links inside the file, and what a hostile file can do.
(require rackunit file/gzip net/base64 racket/list racket/match racket/string "../css.rkt" "../main.rkt" "../outline.rkt" "../steps.rkt" "../values.rkt")

(define (svg #:attrs [attrs "viewBox='0 0 100 100'"] . inside)
  (string->bytes/utf-8 (string-append "<svg xmlns='http://www.w3.org/2000/svg' xmlns:xlink='http://www.w3.org/1999/xlink' " attrs ">" (string-append* inside) "</svg>")))
(define (read . inside) (read-svg (apply svg inside)))
(define (ops . inside) (drawing-ops (apply read inside)))
(define (missing . inside) (string-join (drawing-missing (apply read inside)) "; "))
(define (only . inside) (match (apply ops inside) [(list o) o] [all (error 'only "~s" all)]))
(define (box-of o) (map (lambda (v) (/ (round (* 1000 v)) 1000)) (steps-box (fill-steps o))))
(define (refused bytes) (with-handlers ([exn:fail:user? exn-message]) (read-svg bytes) #f))

(test-case "numbers are the file's own, and never Racket's"
  (check-equal? (numbers-in "1.5-2.5.5,1e2 -.5E-1") '(1.5 -2.5 0.5 100.0 -0.05))
  (for ([s '("#e1e999999999" "1/3" "+inf.0" "" "x")]) (check-false (number-in s) s))
  (check-equal? (numbers-in "1e999 -1e999") '(0.0 0.0))
  (check-equal? (map length-in '("2in" "1cm" "3em" "50%" "7px" "x")) (list 192.0 (/ 96 2.54) 48.0 50.0 7.0 #f)))

(test-case "colors"
  (check-equal? (map color-in '("#f00" "#ff000080" "RebeccaPurple" "rgb(100%, 0%, 50%)" "rgba(1,2,3,.5)" "hsl(120, 100%, 25%)" "transparent" "light-dark(#fff, #000)" "var(--x, blue)" "no"))
                (list '(255 0 0 1) (list 255 0 0 (/ 128 255.0)) '(102 51 153 1) '(255 0 128 1) '(1 2 3 0.5) '(0 128 0 1) '(0 0 0 0) '(255 255 255 1) '(0 0 255 1) #f))
  (check-equal? (color-text '(1 2 255 1) 0.5) "#800102ff"))

(test-case "a path as every program reads it"
  (check-equal? (path-in "M1 2 3 4h1V0z") '((move 1.0 2.0) (line 3.0 4.0) (line 4.0 4.0) (line 4.0 0.0) (close)))
  (check-equal? (path-in "m1,1 l1,0z m5,5 l1,0") '((move 1.0 1.0) (line 2.0 1.0) (close) (move 6.0 6.0) (line 7.0 6.0)))
  (check-equal? (path-in "M0 0L5 5z L9 9") '((move 0.0 0.0) (line 5.0 5.0) (close) (move 0.0 0.0) (line 9.0 9.0)) "after a close, from where the part began")
  (check-equal? (path-in "M0 0 L1 1 oops L2 2") '((move 0.0 0.0) (line 1.0 1.0)) "up to what cannot be read")
  (check-equal? (path-in "L1 1") '())
  (check-equal? (length (path-in "M0 0C1 1 2 2 3 3S4 4 5 5Q6 6 7 7T8 8")) 5)
  ;; half a circle, its flags without spaces
  (define arc (path-in "M0 0a5 5 0 0110 0"))
  (check-equal? (map car arc) '(move curve curve))
  (match-define (list _ _ _ _ x y) (cdr (second arc)))
  (check-= x 5 1e-9)
  (check-= y -5 1e-9))

;; Whether a point is inside, by the nonzero rule.
(define (winding steps x y)
  (for*/sum ([p (in-list (flat-parts steps 0.01))] [points (in-value (cdr p))] [e (in-list (map cons points (append (cdr points) (list (car points)))))])
    (match-define (cons (cons ax ay) (cons bx by)) e)
    (cond [(eq? (> ay y) (> by y)) 0] [(< x (+ ax (/ (* (- bx ax) (- y ay)) (- by ay)))) (if (> by ay) 1 -1)] [else 0])))
(define (in? steps x y) (not (zero? (winding steps x y))))

(test-case "a line along an outline"
  (define bend (path-in "M0 0H50V50"))
  (define (line . more) (keyword-apply stroke-steps '(#:near) '(0.1) bend 10 more))
  (define miter (line))
  (check-true (and (in? miter 25 3) (in? miter 47 25) (in? miter 54 -4) (in? miter 47 3)))
  (check-false (or (in? miter 25 6) (in? miter -1 0) (in? miter 30 30)))
  (define round (stroke-steps bend 10 #:near 0.1 #:join 'round #:cap 'round))
  (check-true (and (in? round -4 0) (in? round 53 -3)))
  (check-false (or (in? round 54.5 -4.5) (in? round -4.5 -4.5)))
  (define bevel (stroke-steps bend 10 #:near 0.1 #:join 'bevel #:cap 'square))
  (check-true (and (in? bevel -4.5 -4.5) (in? bevel 52 -2)))
  (check-false (in? bevel 53 -3))
  (define ring (stroke-steps (oval-steps 0 0 20 20) 4 #:near 0.05))
  (check-true (and (in? ring 20 0.3) (in? ring 0.3 -20)))
  (check-false (or (in? ring 0 0) (in? ring 17 0) (in? ring 23 0)))
  (define dashes (stroke-steps (path-in "M0 0H100") 2 #:near 0.1 #:dashes '(10 5) #:offset 3))
  (check-true (and (in? dashes 5 0.1) (in? dashes 13 0.1)))
  (check-false (or (in? dashes 9 0.1) (in? dashes 24 0.1)))
  (check-equal? (length (flat-parts (stroke-steps (path-in "M5 5h0") 4 #:near 0.1 #:cap 'round) 1)) 1 "a point with round ends is a dot"))

(test-case "the rule evenodd"
  (define hole (evenodd-steps (path-in "M0 0h30v30h-30z M10 10h10v10h-10z") 0.1))
  (check-true (in? hole 5 5))
  (check-false (in? hole 15 15))
  (define star (evenodd-steps (path-in "M50 0L80 90L5 35H95L20 90z") 0.1))
  (check-true (in? star 50 15))
  (check-false (in? star 50 50))
  (define round-hole (evenodd-steps (append (oval-steps 0 0 20 20) (oval-steps 0 0 10 10) (oval-steps 0 0 5 5)) 0.1))
  (check-equal? (map (lambda (x) (in? round-hole x 0.2)) '(15 7 2)) '(#t #f #t))
  (check-true (and (assq 'curve round-hole) #t) "curves stay curves"))

(test-case "the size, and how the drawing stands in it"
  (define (size . attrs) (let ([d (read-svg (svg #:attrs (string-append* attrs)))]) (list (drawing-width d) (drawing-height d))))
  (check-equal? (size "width='2in' height='50'") '(192.0 50.0))
  (check-equal? (size "viewBox='0 0 30 60'") '(30.0 60.0))
  (check-equal? (size "viewBox='0 0 30 60' width='15'") '(15.0 30.0))
  (check-equal? (size "width='100%' height='100%' viewBox='0 0 30 60'") '(30.0 60.0))
  (check-equal? (size "") '(300.0 150.0))
  (define d (read-svg (svg #:attrs "width='200' height='100' viewBox='10 10 50 50'" "<rect x='10' y='10' width='50' height='50'/>")))
  (check-equal? (box-of (first (drawing-ops d))) '(50.0 0.0 150.0 100.0) "all of it, in the middle"))

(test-case "how things look: attributes, rules, styles, and what is round them"
  (define (color . inside) (fill-paint (apply only inside)))
  (check-equal? (color "<g fill='red'><rect width='9' height='9'/></g>") '(255 0 0 1.0))
  (define rules "<style>rect{fill:lime} .a{fill:blue} g > .b{fill:#111} #c{fill:#222} .x .y{fill:#333} @media print{rect{fill:pink}}</style>")
  (check-equal? (color rules "<rect fill='red' width='9' height='9'/>") '(0 255 0 1.0))
  (check-equal? (color rules "<rect class='z a' width='9' height='9'/>") '(0 0 255 1.0))
  (check-equal? (color rules "<g><rect class='a b' width='9' height='9'/></g>") '(17 17 17 1.0))
  (check-equal? (color rules "<rect id='c' class='a' width='9' height='9'/>") '(34 34 34 1.0))
  (check-equal? (color rules "<g class='x'><g><rect class='y' width='9' height='9'/></g></g>") '(51 51 51 1.0))
  (check-equal? (color rules "<rect id='c' style='fill:white !important; x' width='9' height='9'/>") '(255 255 255 1.0))
  (check-equal? (color "<g color='red'><path fill='currentColor' d='M0 0h9v9z' fill-opacity='.5' opacity='.5'/></g>") '(255 0 0 0.25))
  (check-equal? (ops "<rect width='9' height='9' display='none'/><rect width='9' height='9' visibility='hidden'/><rect width='9' height='9' fill='none'/>") '()))

(test-case "moved, turned, used again and cut"
  (check-equal? (box-of (only "<rect transform='translate(10 20) scale(2)' width='5' height='5'/>")) '(10.0 20.0 20.0 30.0))
  (check-equal? (box-of (only "<rect transform='rotate(90 10 10)' x='10' y='10' width='20' height='5'/>")) '(5.0 10.0 10.0 30.0))
  (check-equal? (box-of (only "<defs><rect id='r' width='5' height='5'/></defs><use xlink:href='#r' x='7'/>")) '(7.0 0.0 12.0 5.0))
  (check-equal? (box-of (only "<defs><rect id='r' width='5' height='5'/></defs><g xmlns:q='http://www.w3.org/1999/xlink'><use q:href='#r' x='7'/></g>")) '(7.0 0.0 12.0 5.0) "under another prefix")
  (check-equal? (ops "<defs><rect id='r' width='5' height='5'/></defs><use q:href='#r' x='7'/>") '() "a prefix that is something else")
  (define symbol (only "<symbol id='s' viewBox='0 0 10 10'><rect width='10' height='10'/></symbol><use href='#s' x='10' y='10' width='40' height='40'/>"))
  (check-equal? (group-clip symbol) '(10.0 10.0 50.0 50.0))
  (check-equal? (box-of (first (group-ops symbol))) '(10.0 10.0 50.0 50.0))
  (check-equal? (group-clip (only "<clipPath id='c'><rect x='1' y='2' width='3' height='4'/></clipPath><rect width='9' height='9' clip-path='url(#c)'/>")) '(1.0 2.0 4.0 6.0))
  (check-true (pair? (group-cover (only "<clipPath id='c'><circle r='3'/></clipPath><rect width='9' height='9' clip-path='url(#c)'/>"))))
  (check-equal? (ops "<clipPath id='c'/><rect width='9' height='9' clip-path='url(#c)'/>") '() "cut to nothing"))

(test-case "gradients"
  (define (of . inside) (fill-paint (apply only inside)))
  (define stops "<stop offset='0' stop-color='red'/><stop offset='100%' stop-color='blue' stop-opacity='.5'/>")
  (define across (of "<linearGradient id='g'>" stops "</linearGradient><rect x='10' width='20' height='5' fill='url(#g)'/>"))
  (check-= (linear-a across) 1/20 1e-9)
  (check-= (linear-b across) 0 1e-9)
  (check-= (linear-c across) -1/2 1e-9)
  (check-equal? (linear-stops across) '((0.0 255 0 0 1.0) (1.0 0 0 255 0.5)))
  (define linked (of "<linearGradient id='g'>" stops "</linearGradient><linearGradient id='h' xlink:href='#g' gradientUnits='userSpaceOnUse' x2='0' y2='10'/><rect width='9' height='9' fill='url(#h)'/>"))
  (check-= (linear-b linked) 1/10 1e-9)
  (check-true (radial? (of "<radialGradient id='g'>" stops "</radialGradient><rect width='9' height='9' fill='url(#g)'/>")))
  (check-equal? (of "<rect width='9' height='9' fill='url(#gone) green'/>") '(0 128 0 1.0)))

(test-case "arrowheads turn with their line"
  (define all (ops "<marker id='m' orient='auto' markerWidth='4' markerHeight='4' refX='4' refY='2'><path d='M0 0L4 2L0 4z'/></marker><path d='M10 10V50' stroke='black' stroke-width='2' marker-end='url(#m)'/>"))
  (check-equal? (box-of (last all)) '(6.0 42.0 14.0 50.0)))

(test-case "words: where each line begins, and what goes on in it"
  (define t (ops "<text x='5' y='10' text-anchor='middle' font-size='10' font-family='\"My Font\", serif'>One  <tspan font-weight='bold'>two</tspan>\n three <tspan x='5' dy='1.2em'>next</tspan></text>"))
  (check-equal? (length t) 2)
  (check-equal? (map piece-text (words-pieces (first t))) '("One " "two" " three"))
  (check-equal? (map piece-weight (words-pieces (first t))) '(400 700 400))
  (check-equal? (piece-families (first (words-pieces (first t)))) '("My Font" "serif"))
  (check-equal? (words-anchor (first t)) 'middle)
  (check-equal? (piece-dy (first (words-pieces (second t)))) 12.0)
  (define lines (ops "<text y='10'><tspan x='0'>a</tspan><tspan x='0' dy='5'>b</tspan><tspan x='0' dy='5'>c</tspan></text>"))
  (check-equal? (map (lambda (w) (+ (words-y w) (piece-dy (first (words-pieces w))))) lines) '(10.0 15.0 20.0) "each lower than the one before")
  (define small (words-pieces (only "<text font-size='10'>H<tspan baseline-shift='sub'>2</tspan>O</text>")))
  (check-equal? (map piece-dy small) '(0.0 2.0 -2.0))
  (check-equal? (map words-x (ops "<text x='1 5 9' y='3'>abc</text>")) '(1.0 5.0 9.0))
  (check-equal? (words-fit (only "<text textLength='44'>abc</text>")) 44.0)
  (define web (ops "<foreignObject width='50' height='40'><div xmlns='http://www.w3.org/1999/xhtml'>One<br/><b>two</b><script>no</script></div></foreignObject>"))
  (check-equal? (map (lambda (w) (piece-text (first (words-pieces w)))) web) '("One" "two"))
  (define chosen (only "<switch><foreignObject width='9' height='9'><p>web</p></foreignObject><text>plain</text></switch>"))
  (check-equal? (piece-text (first (words-pieces chosen))) "plain"))

(test-case "what is left out is said"
  (check-regexp-match "scripts" (missing "<script>alert(1)</script>"))
  (check-regexp-match "Inkscape" (missing "<flowRoot><flowPara>Words</flowPara></flowRoot>"))
  (check-equal? (missing "<flowRoot><flowPara> </flowPara></flowRoot><metadata/>") "")
  (check-regexp-match "movement" (missing "<rect width='9' height='9'><animate/></rect><animate/>"))
  (check-regexp-match "outside the file" (missing "<image href='http://example.com/a.png' width='5' height='5'/>"))
  (check-regexp-match "outside the file" (missing "<image href='file:///etc/passwd' width='5' height='5'/>"))
  (check-regexp-match "parts of other files" (missing "<use href='other.svg#a'/>"))
  (check-regexp-match "damaged drawing" (missing "<image href='data:image/svg+xml,&lt;svg>&lt;g>' width='5' height='5'/>"))
  (check-regexp-match "effects" (missing "<filter id='f'><feTurbulence/></filter><rect width='9' height='9' filter='url(#f)'/>"))
  (check-equal? (missing "<rect width='9' height='9'/><metadata/><title>x</title>") ""))

;; The same, but for how a number is rounded.
(define-check (check-near actual expected)
  (define (near? a b) (cond [(and (number? a) (number? b)) (< (abs (- a b)) 1e-6)] [(and (pair? a) (pair? b)) (and (near? (car a) (car b)) (near? (cdr a) (cdr b)))] [else (equal? a b)]))
  (unless (near? actual expected) (fail-check (format "~s and not ~s" actual expected))))
(test-case "of a switch, the words that a person would see"
  (define (chosen beside)
    (define all (ops "<switch><foreignObject width='100%' height='100%'><div xmlns='http://www.w3.org/1999/xhtml' style='display:flex;align-items:unsafe center;justify-content:unsafe center;width:58px;height:1px;padding-top:30px;margin-left:21px'>"
                     "<div><div style='font-size:12px;white-space:normal'>Pay the office bill</div></div></div></foreignObject><text>" beside "</text></switch>"))
    (for/list ([w all]) (list (piece-text (first (words-pieces w))) (words-x w) (words-anchor w))))
  (for ([beside '("[Not supported by viewer]" "Text is not SVG - cannot display" "Pay the..." " ")])
    (check-near (chosen beside) '(("Pay the" 50.0 middle) ("office bill" 50.0 middle))))
  (check-near (map first (chosen "Pay the bill")) '("Pay the bill"))
  (check-equal? (length (ops "<switch><foreignObject width='90' height='20' requiredExtensions='http://www.w3.org/1999/xhtml'><p>Seen</p></foreignObject><text>[Not supported by viewer]</text></switch>")) 1))

(test-case "words are never lost for the paint they have"
  (define grad "<linearGradient id='g'><stop stop-color='#fff'/><stop offset='1' stop-color='navy'/></linearGradient>")
  (match (only grad "<text x='5' y='20' fill='url(#g)'>abc</text>")
    [(group _ _ (list (? words?)) #f (list (fill (? linear?) _))) (void)])
  (define (color-of . inside) (piece-color (first (words-pieces (last (apply ops inside))))))
  (check-near (color-of grad "<text fill='url(#g)'>a<tspan fill='red'>b</tspan></text>") '(0 0 128 1))     ; parts of other colors: the one that is seen best
  (check-near (color-of grad "<text fill='none' stroke='url(#g)'>a</text>") '(0 0 128 1))
  (check-near (color-of "<text fill='url(#no) green'>a</text>") '(0 128 0 1))
  (check-near (color-of "<text fill='url(#no)'>a</text>") '(0 0 0 1)))

(test-case "colors that nobody knows, and what CSS says loudest"
  (define (color . inside) (fill-paint (last (apply ops inside))))
  (define box "width='9' height='9'")
  (check-near (color "<rect fill='#zz' " box "/>") '(0 0 0 1))
  (check-near (color "<g fill='teal'><rect fill='nocolor' " box "/></g>") '(0 128 128 1))
  (check-near (color "<rect fill='url(#no) red' " box "/>") '(255 0 0 1))
  (check-near (color "<rect style='/* fill:red; */ fill: blue' " box "/>") '(0 0 255 1))
  (check-near (color "<style>.a{fill:red!important}</style><rect class='a' style='fill:blue' " box "/>") '(255 0 0 1))
  (for ([test '("[data-k]" "rect[data-k='one two']" "[data-k~=two]" "[data-k^=one]" "[data-k$='two']" "[data-k*='e t']")])
    (check-near (color "<style>" test "{fill:red}</style><rect data-k='one two' " box "/>") '(255 0 0 1)))
  (check-near (color "<style>[data-k=two]{fill:red}</style><rect data-k='one two' " box "/>") '(0 0 0 1))
  (check-near (linear-stops (color "<g color='red'><linearGradient id='g'><stop stop-color='currentColor'/><stop offset='1'/></linearGradient></g><rect fill='url(#g)' " box "/>"))
                '((0 255 0 0 1) (1.0 0 0 0 1))))        ; currentColor is that of where the gradient stands

(test-case "symbols, arrowheads, clips and turns about a point"
  (define (box . inside) (define all (steps-box (append-map fill-steps (filter fill? (apply ops inside))))) (map (lambda (v) (/ (round (* 100 v)) 100)) all))
  (check-near (box "<rect x='10' y='10' width='20' height='10' style='transform:rotate(90deg);transform-origin:20px 15px'/>") '(15.0 5.0 25.0 25.0))
  (match (only "<symbol id='s' opacity='.5' x='5'><rect width='9' height='9'/></symbol><use href='#s' x='10' width='50' height='50'/>")
    [(group 1/2 #f #f #f (list (group _ clip _ _ _))) (check-near clip '(15.0 0.0 65.0 50.0))]
    [(group opacity _ _ _ (list (group _ clip _ _ _))) (check-near (cons opacity clip) '(0.5 15.0 0.0 65.0 50.0))])
  (check-near (box "<marker id='m' markerUnits='userSpaceOnUse' markerWidth='10' markerHeight='10' refX='5' refY='5'><path d='M0 0H10V10H0z' fill='context-stroke'/></marker><path d='M20 20H60' stroke='red' stroke-width='4' marker-end='url(#m)'/>")
                '(20.0 15.0 65.0 25.0))
  (match (only "<clipPath id='c' transform='translate(20 0)'><rect width='10' height='10'/></clipPath><rect width='90' height='90' clip-path='url(#c)'/>")
    [(group _ clip _ _ _) (check-near clip '(20.0 0.0 30.0 10.0))]))

(test-case "a drawing inside the drawing, whichever way it is written"
  (define inner #"<svg xmlns='http://www.w3.org/2000/svg' width='10' height='20'><rect width='10' height='20' fill='red'/></svg>")
  (define packed (let ([o (open-output-bytes)]) (gzip-through-ports (open-input-bytes inner) o #f 0) (get-output-bytes o)))
  (define (coded bs) (bytes->string/latin-1 (base64-encode bs #"")))
  (for ([data (list (string-append "image/svg+xml;base64," (coded inner)) (string-append "image/svg+xml;base64," (coded packed)) (string-append ";base64," (coded inner))
                    (string-append "image/svg+xml;utf8," (string-replace (string-replace (bytes->string/latin-1 inner) "<" "%3C") "'" "%27")))])
    (match (only "<image x='50' y='10' width='40' height='40' href='data:" data "'/>")
      [(group _ _ _ _ (list (fill color steps))) (check-near (cons color (steps-box steps)) '((255 0 0 1) 60.0 10.0 80.0 50.0))]))
  ;; one in another in another, each asking for a file
  (check-regexp-match "outside the file" (missing "<image width='9' height='9' href='data:image/svg+xml;base64," (coded (svg "<image href='file:///etc/passwd' width='5' height='5'/>")) "'/>")))

(test-case "effects are steps, and what they leave out is said"
  (match (only "<filter id='f'><feGaussianBlur stdDeviation='2 3'/><feOffset dx='1' result='o'/><feMerge><feMergeNode in='o'/><feMergeNode in='SourceGraphic'/></feMerge></filter><g transform='scale(2)'><rect width='10' height='10' filter='url(#f)'/></g>")
    [(filtered effects box linear? _ _)
     (check-near effects '((0 (source) blur 4.0 6.0) (1 (0) offset 2.0 0.0) (2 (1 source) merge)))
     (check-near box '(-2.0 -2.0 22.0 22.0))
     (check-true linear?)])
  (check-match (only "<rect width='9' height='9' style='filter:drop-shadow(1px 2px 3px red)'/>") (filtered (list _ _ (list 2 '() 'flood '(255 0 0 1) #f) _ _) _ #f _ _))
  (check-match (last (ops "<rect width='9' height='9'/><rect width='9' height='9' style='mix-blend-mode:multiply'/>")) (mixed 'multiply (list (? fill?)))))

(test-case "what is not valid is as if it were not there"
  (for ([f '("blur(10%)" "blur(-1px)" "brightness(-1)" "saturate(-10%)" "hue-rotate(45)" "opacity(x)")])
    (check-true (fill? (only (format "<rect width='9' height='9' style='filter:~a'/>" f))) f))
  (for ([f '("blur(1px)" "brightness(150%)" "hue-rotate(45deg)" "hue-rotate(0)" "invert()")])
    (check-true (filtered? (only (format "<rect width='9' height='9' style='filter:~a'/>" f))) f))
  (define (first-color order) (fill-paint (first (ops (format "<rect width='9' height='9' fill='red' stroke='blue' style='paint-order:~a'/>" order)))))
  (check-near (map first-color '("stroke" "markers stroke" "fill" "stroke junk" "stroke stroke" "normal"))
              '((0 0 255 1) (0 0 255 1) (255 0 0 1) (255 0 0 1) (255 0 0 1) (255 0 0 1)))
  (check-near (fill-paint (only "<style type='TEXT/CSS'>rect{fill:red}</style><rect width='9' height='9'/>")) '(255 0 0 1))
  (check-true (fill? (only "<rect width='9' height='9' mix-blend-mode='multiply'/>")) "no attribute"))

(test-case "a clip in parts of the box turns with what it is for, and by its own transform"
  (define (clip-box clip shape)
    (match (only (format "<clipPath id='c' clipPathUnits='objectBoundingBox' ~a/></clipPath>" clip) shape)
      [(group _ box cover _ _) (map round (or box (steps-box (fill-steps (first cover)))))]))
  (check-equal? (clip-box "><rect width='.5' height='1' opacity='0'" "<rect x='10' y='10' width='40' height='20' clip-path='url(#c)'/>") '(10.0 10.0 30.0 30.0))
  ;; the left half of one that is turned a quarter is its upper half
  (check-equal? (clip-box "><rect width='.5' height='1'" "<rect width='40' height='20' transform='translate(50 10) rotate(90)' clip-path='url(#c)'/>") '(30.0 10.0 50.0 30.0))
  (check-equal? (clip-box "transform='translate(5 0)'><rect width='.5' height='1'" "<rect x='10' y='10' width='40' height='20' clip-path='url(#c)'/>") '(15.0 10.0 35.0 30.0)))

(test-case "hundreds of shadows are not too much, and thousands of masks are"
  (define shadow "<filter id='f'><feOffset/><feGaussianBlur stdDeviation='1'/><feOffset/><feOffset/><feMerge><feMergeNode/><feMergeNode in='SourceGraphic'/></feMerge></filter>")
  (define many (ops shadow (string-append* (make-list 900 "<circle r='5' filter='url(#f)'/>"))))
  (check-equal? (length many) 900)
  (define (corners-of o) (length (fill-steps (first (filtered-ops o)))))
  (check-equal? (corners-of (last many)) (corners-of (first many)) "the last is as round as the first")
  (check-regexp-match "too much" (refused (svg "<mask id='m'><rect width='9' height='9'/></mask>" (string-append* (make-list 11000 "<rect width='9' height='9' mask='url(#m)'/>"))))))

(test-case "the end of words is not cut off by a guess at how long they are"
  (define words "<text x='5' y='40' font-family='monospace' font-size='20' ~a>illicit lili</text>")
  (match (only "<filter id='f'><feOffset/></filter>" (format words "filter='url(#f)'")) [(filtered _ (list _ _ r _) _ _ _) (check-true (> r (+ 5 (* 12 12.1))))])
  (match (only "<mask id='m'><rect width='900' height='90' fill='#fff'/></mask>" (format words "mask='url(#m)'")) [(group _ (list _ _ r _) _ _ _) (check-true (> r (+ 5 (* 12 12.1))))]))

(test-case "letters of other alphabets, from the encoding that the file names"
  (define russian (let ([c (bytes-open-converter "UTF-8" "windows-1251")]) (define-values (out _n _s) (bytes-convert c (string->bytes/utf-8 "Привет"))) (bytes-close-converter c) out))
  (define d (read-svg (bytes-append #"<?xml version='1.0' encoding='windows-1251'?><svg xmlns='http://www.w3.org/2000/svg'><text>" russian #"</text></svg>")))
  (check-equal? (piece-text (first (words-pieces (first (drawing-ops d))))) "Привет"))

(test-case "other programs' files: a document type, a prefix, other encodings"
  (define typed (bytes-append #"\357\273\277<?xml version='1.0'?><!-- a -- b --><!DOCTYPE svg PUBLIC \"-//W3C//DTD SVG 1.1//EN\" \"http://www.w3.org/x.dtd\" [<!ENTITY ns \"http://www.w3.org/2000/svg\">]>\n"
                              (svg "<rect width='9' height='9'/>")))
  (check-true (looks-like-svg? typed))
  (check-equal? (length (drawing-ops (read-svg typed))) 1)
  ;; Illustrator's names for its styles and addresses; one of another name, or of markup, stays as it is
  (define named (bytes-append #"<!DOCTYPE svg [<!ENTITY ns 'http://www.w3.org/2000/svg'> <!ENTITY st0 \"fill:#FF0000;font-family:'A'\"> <!ENTITY x '&st0;'> <!ENTITY y '<g/>'>]>"
                              #"<svg xmlns='&ns;' xmlns:x='&ns_extend;'><rect style='&st0;' width='9' height='9'/><x:thing/></svg>"))
  (check-equal? (map fill-paint (drawing-ops (read-svg named))) '((255 0 0 1.0)))
  (check-equal? (drawing-missing (read-svg named)) '())
  (define many (bytes-append #"<!DOCTYPE svg [<!ENTITY a '" (make-bytes 20000 97) #"'>]><svg><desc>" (apply bytes-append (make-list 10000 #"&a;")) #"</desc></svg>"))
  (check-true (drawing? (read-svg many)) "no more than so much is put in")
  (check-equal? (length (drawing-ops (read-svg #"<s:svg xmlns:s='http://www.w3.org/2000/svg'><s:rect width='9' height='9'/><rect width='9' height='9'/></s:svg>"))) 1)
  (define wide (let ([c (bytes-open-converter "UTF-8" "UTF-16LE")]) (let-values ([(out _n _s) (bytes-convert c (svg "<rect width='9' height='9'/>"))]) (bytes-append #"\377\376" out))))
  (check-true (looks-like-svg? wide))
  (check-equal? (length (drawing-ops (read-svg wide))) 1)
  (for ([no '(#"" #"<html><svg/></html>" #"text <svg/>" #"\211PNG\r\n" #"<?xml version='1.0'?><note/>" #"<svgx/>")]) (check-false (looks-like-svg? no))))

(test-case "a hostile file ends soon, with a sentence or a drawing"
  (define-syntax-rule (soon seconds e) (let ([from (current-inexact-milliseconds)]) (begin0 e (check-true (< (- (current-inexact-milliseconds) from) (* 1000 seconds)) (format "~a ms" (- (current-inexact-milliseconds) from))))))
  (check-regexp-match "damaged" (refused #"<svg><g></svg>"))
  (check-regexp-match "nested" (refused (svg (string-append* (append (make-list 1000 "<g>") (make-list 1000 "</g>"))))))
  ;; one that is used ten times by each of the next, ten times over
  (define bomb (string-append* "<rect id='a0' width='1' height='1'/>" (for/list ([i 10]) (format "<g id='a~a'>~a</g>" (add1 i) (string-append* (make-list 10 (format "<use href='#a~a'/>" i)))))))
  (check-regexp-match "too much" (soon 20 (refused (svg bomb))))
  (check-equal? (ops "<g id='a'><use href='#b'/></g><g id='b'><use href='#a'/></g>") '() "in a circle")
  (check-not-false (read "<linearGradient id='a' href='#b'/><linearGradient id='b' href='#a'/><rect fill='url(#a)' width='9' height='9'/>"))
  (check-not-false (read "<pattern id='p' width='1' height='1'><rect width='9' height='9' fill='url(#p)'/></pattern><rect fill='url(#p)' width='9' height='9'/>"))
  (check-not-false (read "<clipPath id='c' clip-path='url(#c)'><rect width='9' height='9'/></clipPath><rect clip-path='url(#c)' width='9' height='9'/>"))
  (check-not-false (read "<mask id='c'><rect width='9' height='9' mask='url(#c)'/></mask><rect mask='url(#c)' width='9' height='9'/>"))
  (check-not-false (read "<marker id='m'><path d='M0 0h9' marker-end='url(#m)'/></marker><path d='M0 0h9' marker-end='url(#m)'/>"))
  (check-not-false (soon 5 (read "<path d='M0 0H1000000' stroke='red' stroke-dasharray='0.0001'/>")))
  (check-not-false (read "<rect width='1e300' height='1e308' transform='scale(1e9) scale(1e9) scale(1e9)' stroke='red'/><path d='M1e999 0L1 1'/><circle r='-5'/>"))
  (check-regexp-match "fine pattern" (missing "<pattern id='p' width='.001' height='.001' patternUnits='userSpaceOnUse'><rect width='9' height='9'/></pattern><rect fill='url(#p)' width='99' height='99'/>"))
  ;; rules that look at everything round an element
  (define css (string-append "<style>" (string-append* (for/list ([i 2000]) (format "g g g g g g g g g g .q rect{fill:#~a}" (+ 100 (modulo i 800))))) "</style>"))
  (check-not-false (soon 10 (read css (string-append* (append (make-list 150 "<g>") (make-list 50 "<rect width='1' height='1'/>") (make-list 150 "</g>")))))))

(test-case "rules read what a stranger writes"
  (define-values (says must) (read-declarations "a:b;/* e:f; */ c : url(x;y) ;;d; g: h !important"))
  (check-equal? says '((a . "b") (c . "url(x;y)")))
  (check-equal? must '((g . "h")))
  (check-equal? (hash-count (read-rules "a{b:c} @x{y{z:1}} a:hover{b:c} a+b{c:d} <!-- .k{l:m} --> /* .n{o:p}")) 2))
