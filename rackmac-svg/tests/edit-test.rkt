#lang racket/base
;; Changes to an SVG file: what is done to the one thing, and that every other byte is as it was. The files are made up here.
(require rackunit racket/list racket/match racket/string "../edit.rkt" "../main.rkt")

(define file
  (string-append "<?xml version='1.0'?>\n<!DOCTYPE svg [ <!ENTITY a \"x>y\"> ]>\n<!-- kept: < & > -->\n"
                 "<svg xmlns='http://www.w3.org/2000/svg' xmlns:my='urn:mine' viewBox='0 0 200 100' width='400' my:odd = \"1\">\n"
                 "  <style>.r { fill: red } #o { stroke: blue !important }</style>\n"
                 "  <rect id='a' class='r'   x='10' y='10' width='20' height='10' my:more='&lt;'/>\n"
                 "  <my:thing><rect width='5' height='5'/></my:thing>\n"
                 "  <g id='pair' fill='green'><circle cx='60' cy='20' r='10'/><path d='M80 10h10v10h-10z' transform='rotate(0)' style='fill:yellow; opacity:1'/></g>\n"
                 "  <text x='10' y='80' textLength='30'>Old <!-- c --></text>\n"
                 "  <line id='o' x1='100' y1='80' x2='140' y2='60' stroke='black'/>\n"
                 "  <use href='#a' y='30'/>\n"
                 "</svg>\n"))
(define bs (string->bytes/utf-8 file))
(define v (read-things bs))
(define (rounded all) (map (lambda (n) (/ (round (* 100 n)) 100)) all))
(define (box v place) (rounded (thing-box v place)))
;; The file with one piece of it put in the place of another; an error where that piece is not in it.
(define (with . changes)
  (let loop ([s file] [changes changes])
    (match changes ['() s] [(list* old new more) (unless (string-contains? s old) (error 'with "~s" old)) (loop (string-replace s old new #:all? #f) more)])))
(define (said new) (if (bytes? new) (bytes->string/utf-8 new) (error 'said "~a" new)))

(test-case "what a person takes for one thing, and which is at a point"
  (check-equal? (things-places v) '((1) (3) (4) (5) (6)))
  (check-equal? (box v '(1)) '(20.0 20.0 60.0 40.0) "in the drawing's units, two for each of the root's")
  (check-equal? (thing-at v 40 30) '(1))
  (check-equal? (thing-at v 40 90) '(6))
  (check-equal? (thing-at v 120 40) '(3) "the group")
  (check-equal? (thing-at v 120 40 #:within '(3)) '(3 0) "a second click goes in")
  (check-equal? (thing-at v 170 30 #:within '(3 0)) '(3 1) "and the one beside it is as near")
  (check-equal? (thing-at v 40 30 #:within '(3 0)) '(1))
  (check-false (thing-at v 300 20))
  (check-false (thing-at v 240 146))
  (check-equal? (thing-at v 240 146 #:reach 5) '(5) "a line is hit from near by"))

(test-case "layers and what holds all are gone through"
  (define (places . inside) (things-places (read-things (string->bytes/utf-8 (string-append "<svg xmlns='http://www.w3.org/2000/svg' xmlns:i='urn:i'>" (string-append* inside) "</svg>")))))
  (define one "<rect width='9' height='9'/>")
  (check-equal? (places "<g><g>" one one "</g></g>") '((0 0 0) (0 0 1)))
  (check-equal? (places "<g i:groupmode='layer'>" one one "</g>" one) '((0 0) (0 1) (1)))
  (check-equal? (places "<g>" one one "</g><g/>" one) '((0) (2)))
  (check-equal? (places "<defs>" one "</defs><switch><g>" one "</g></switch>" one) '((1) (2))))

(test-case "a move is a word in front of its transform, or that word changed, and nothing else"
  (define (moved v place dx dy) (match-let ([(and from (list l t r b)) (thing-box v place)]) (things-with-box v place from (list (+ l dx) (+ t dy) (+ r dx) (+ b dy)))))
  (define once (moved v '(1) 10 -4))
  (check-equal? (said once) (with "<rect id" "<rect transform=\"translate(5 -2)\" id"))
  (define again (read-things once))
  (check-equal? (box again '(1)) '(30.0 16.0 70.0 36.0))
  (check-equal? (said (moved again '(1) 10 4)) (with "<rect id" "<rect transform=\"translate(10 0)\" id"))
  (check-equal? (moved again '(1) -10 4) (string->bytes/utf-8 (with "<rect id" "<rect id")) "back where it was, as it was written")
  (check-equal? (said (moved v '(3 1) 2 0)) (with "'rotate(0)'" "\"translate(1 0) rotate(0)\"")))

(test-case "a rectangle or a circle gets other numbers, and what is turned or a path a matrix"
  (check-equal? (said (things-with-box v '(1) (thing-box v '(1)) '(20 20 100 50))) (with "x='10' y='10' width='20' height='10'" "x=\"10\" y=\"10\" width=\"40\" height=\"15\""))
  (check-equal? (said (things-with-box v '(3 0) (thing-box v '(3 0)) '(100 20 180 100))) (with "cx='60' cy='20' r='10'" "cx=\"70\" cy=\"30\" r=\"20\""))
  (define path (read-things (things-with-box v '(3 1) (thing-box v '(3 1)) '(160 20 200 30))))
  (check-equal? (box path '(3 1)) '(160.0 20.0 200.0 30.0))
  ;; with its line, which stays as wide
  (define lined (read-things #"<svg xmlns='http://www.w3.org/2000/svg'><rect x='10' y='10' width='20' height='20' stroke='red' stroke-width='4'/></svg>"))
  (check-equal? (box lined '(0)) '(8.0 8.0 32.0 32.0))
  (check-regexp-match "x=\"10\" y=\"10\" width=\"40\" height=\"20\"" (things-with-box lined '(0) (thing-box lined '(0)) '(8 8 52 32)))
  (define turned (read-things #"<svg xmlns='http://www.w3.org/2000/svg'><rect width='20' height='20' transform='translate(50 50) rotate(45)'/></svg>"))
  (match-define (list l t r b) (thing-box turned '(0)))
  (check-equal? (box (read-things (things-with-box turned '(0) (list l t r b) (list l t (+ r 10) b))) '(0)) (rounded (list l t (+ r 10) b))))

(test-case "a color goes where the file says it, and where its rules are stronger into its style"
  (define (colored place which color) (said (things-with-color v place which color)))
  (check-equal? (map (lambda (p) (thing-color v p 'fill)) '((1) (3) (3 1))) '("#ff0000" "#008000" "#ffff00"))
  (check-equal? (colored '(1) 'fill "#123456") (with "<rect id" "<rect style=\"fill:#123456\" id"))
  (check-equal? (colored '(3 1) 'fill 'none) (with "fill:yellow" "fill:none"))
  (check-equal? (colored '(3) 'fill "#123456") (with "<circle" "<circle fill=\"#123456\"" "fill:yellow" "fill:#123456") "in a group each that has one")
  (check-equal? (colored '(5) 'stroke "#123456") (with "<line id" "<line style=\"stroke:#123456 !important\" id"))
  (check-equal? (thing-color (read-things (things-with-color v '(5) 'stroke "#123456")) '(5) 'stroke) "#123456")
  (check-pred string? (things-with-color v '(3) 'stroke "#123456")))

(test-case "the ends of a line, and words"
  (check-equal? (map (lambda (p) (rounded (list (car p) (cdr p)))) (thing-ends v '(5))) '((200.0 160.0) (280.0 120.0)))
  (check-equal? (said (things-with-ends v '(5) '(200 . 160) '(300 . 100))) (with "x1='100' y1='80' x2='140' y2='60'" "x1=\"100\" y1=\"80\" x2=\"150\" y2=\"50\""))
  (check-false (thing-ends v '(1)))
  (check-equal? (thing-words v '(4)) "Old")
  (check-equal? (said (things-with-words v '(4) "A < \u00E9")) (with " textLength='30'" "" "Old " "A &lt; &#233;"))
  (check-equal? (thing-words (read-things (things-with-words v '(4) "A < \u00E9")) '(4)) "A < \u00E9")
  (check-pred string? (things-with-words v '(4) " "))
  (define spread (read-things #"<svg xmlns='http://www.w3.org/2000/svg'><text y='9'><tspan>a</tspan><tspan>b</tspan></text><text x='1 5 9' y='30'>abc</text></svg>"))
  (check-equal? (map (lambda (p) (thing-words spread p)) '((0) (1))) '(#f #f)))

(test-case "taken out, unless others are made of it"
  (check-equal? (said (things-without v '(5))) (with "\n  <line id='o' x1='100' y1='80' x2='140' y2='60' stroke='black'/>" ""))
  (define used (things-without v '(1)))
  (check-equal? (said used) (with "<rect id='a'" "<defs><rect id='a'" "my:more='&lt;'/>" "my:more='&lt;'/></defs>"))
  (define after (read-things used))
  (check-equal? (box after '(6)) (box v '(6)))
  (check-false (thing-box after '(1))))

(test-case "a new one is on top, in the middle, and in the file's own way of writing"
  (for ([form (list 'rectangle 'rounded 'oval 'line 'arrow (cons 'words "Hi & bye"))])
    (define-values (new place) (things-with-added v form))
    (define s (said new))
    (check-equal? place '(7))
    (check-equal? (regexp-replace #rx"\n  <[^\n]*(\n</svg>\n)$" s "\\1") file "on a line of its own")
    (define again (read-things new))
    (match-define (list l t r b) (thing-box again place))
    (check-true (< (abs (- (/ (+ l r) 2) 200)) 12) (format "~a" form)))
  (define (added file) (let-values ([(new _) (things-with-added (read-things file) 'rectangle)]) new))
  (check-regexp-match #rx#"^<s:svg xmlns:s='http://www.w3.org/2000/svg'><s:rect [^>]*/></s:svg>$" (added #"<s:svg xmlns:s='http://www.w3.org/2000/svg'/>"))
  (define-values (arrow place) (things-with-added v 'arrow))
  (define a (read-things arrow))
  (define moved (read-things (things-with-ends a place '(100 . 100) '(100 . 20))))
  (check-equal? (map (lambda (p) (rounded (list (car p) (cdr p)))) (thing-ends moved place)) '((100.0 100.0) (100.0 20.0)))
  (define head (- (third (thing-box moved place)) (first (thing-box moved place))))
  (check-true (< 5 head 20) "its head goes along"))

(test-case "Undo, and files that are only looked at"
  (define-values (new _) (things-with-added v 'oval))
  (define change (bytes-difference bs new))
  (define-values (there back) (bytes-with-difference bs change))
  (check-equal? there new)
  (define-values (again forth) (bytes-with-difference there back))
  (check-equal? again bs)
  (check-equal? forth change)
  (check-exn exn:fail? (lambda () (bytes-with-difference #"another" change)))
  (check-false (read-things (bytes-append #"\377\376" (let ([o (bytes-open-converter "UTF-8" "UTF-16LE")]) (let-values ([(out _n _s) (bytes-convert o bs)]) out))))))

(test-case "what a style of the file places is not moved"
  (define styled (read-things #"<svg xmlns='http://www.w3.org/2000/svg'><style>rect{transform:translate(5px,5px)}</style><rect width='9' height='9'/><circle r='9' style='transform:scale(2)'/></svg>"))
  (check-equal? (map (lambda (p) (thing-movable? styled p)) '((1) (2))) '(#f #f))
  (check-pred string? (things-with-box styled '(1) '(0 0 9 9) '(1 0 10 9))))
