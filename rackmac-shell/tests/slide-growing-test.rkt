#lang racket/base
;; A text box on a slide that grows with its words, and what a line made by Return at the start of another looks like. The files are made here.
(require "isolated.rkt" "part-code.rkt" (only-in "support.rkt" start-shell!) rackunit racket/list racket/match racket/math racket/string
         (only-in "../../rackmac-pptx/tests/build.rkt" box deck-file rect-form shape sheet)
         (only-in "../../rackmac-pptx/main.rkt" open-presentation paragraph-look-align paragraph-look-end presentation-frame presentation-movable)
         "../../rackmac-slides/main.rkt" (only-in "../slide-paint.rkt" shape-words-extent))

(start-shell!)
(part-names 'slides "change.rkt" slide-file-with-words slide-file-with-box slide-thing-moved)

(define slide "ppt/slides/slide1.xml")
(define place '(2))
(define (paragraphs n) (string-append* (make-list n "<a:p><a:r><a:rPr sz=\"2000\"/><a:t>Words</a:t></a:r></a:p>")))
(define (words-of n) (string-join (make-list n "Words") "\n"))
(define (file look body-attrs n #:more [more "<a:spAutoFit/>"])
  (open-presentation (deck-file (list (sheet "sld" (shape #:look look #:body (format "<a:bodyPr tIns=\"0\" bIns=\"0\" lIns=\"0\" rIns=\"0\"~a>~a</a:bodyPr>~a" body-attrs more (paragraphs n))))))))
(define (form name) (string-append (box 100 100 200 24) (rect-form name)))
(define (box-of p) (let ([b (frame-box (presentation-frame p slide place))]) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
(define (typed p n m) (slide-file-with-words p slide place (words-of n) (words-of m)))
(define line (/ (cdr (shape-words-extent (presentation-frame (file (form "rect") "" 10) slide place))) 10))
(define (near? a b) (andmap (lambda (x y) (< (abs (- x y)) 0.3)) a b))
(define-check (check-box p expected) (unless (near? (box-of p) expected) (fail-check (format "~a, not ~a" (box-of p) expected))))

(test-case "it is as high as its words, and the side stays that they are lined up at"
  (define top (typed (file (form "rect") "" 1) 1 3))
  (check-box top (list 100 100 200 (* 3 line)))
  (check-box (typed top 3 2) (list 100 100 200 (* 2 line)))
  (check-box (slide-file-with-words top slide place (words-of 3) "") (list 100 100 200 line))
  (check-box (typed (file (form "rect") " anchor=\"b\"" 1) 1 3) (list 100 (- 124 (* 3 line)) 200 (* 3 line)))
  (check-box (typed (file (form "rect") " anchor=\"ctr\"" 1) 1 3) (list 100 (- 112 (* 3/2 line)) 200 (* 3 line))))

(test-case "one that does not grow stays, and so does one whose words take the same room"
  (for ([more '("" "<a:noAutofit/>" "<a:normAutofit/>")]) (check-equal? (box-of (typed (file (form "rect") "" 1 #:more more) 1 3)) '(100.0 100.0 200.0 24.0)))
  (define wide (file (string-append (box 100 100 200 90) (rect-form "rect")) "" 1))
  (check-equal? (box-of (slide-file-with-words wide slide place "Words" "Word")) '(100.0 100.0 200.0 90.0)))

(test-case "an oval grows until the words have their room in it"
  (define p (typed (file (form "ellipse") "" 1) 1 4))
  (define f (presentation-frame p slide place))
  (check-true (< (abs (- (fourth (hash-ref (frame-attrs f) 'text-box)) (* 4 line))) 0.3))
  (check-equal? (take (box-of p) 3) '(100.0 100.0 200.0)))

(test-case "lines that do not go on below make it wider, and one that is turned keeps its upper edge"
  (define p (slide-file-with-words (file (form "rect") " wrap=\"none\"" 1) slide place "Words" "Words and many more of them on this line"))
  (check-true (> (third (box-of p)) 250))
  (check-true (near? (take (box-of p) 2) '(100 100)))
  (define turned (regexp-replace #rx"<a:xfrm" (form "rect") "<a:xfrm rot=\"5400000\""))
  (define q (typed (file turned "" 1) 1 3))
  ;; its middle was at 200, 112, and its upper edge is to the right of that
  (match-define (list x y w h) (box-of q))
  (check-true (near? (list w h (+ x (/ w 2) (/ h 2)) (+ y (/ h 2))) (list 200 (* 3 line) 212 112))))

(test-case "larger letters and a narrower box make it higher"
  (define p (file (form "rect") "" 1))
  (define m (presentation-movable p slide place))
  (check-box (slide-file-with-box p slide (slide-thing-moved m '(100 100 40 24))) (list 100 100 40 (* 2 line)))
  (check-equal? (box-of (slide-file-with-box p slide (slide-thing-moved m '(150 90 200 24)))) '(150.0 90.0 200.0 24.0)))

(test-case "Return at the start of a line puts one like it above it, at the end of the other line one like that"
  (define (said align size word) (format "<a:p><a:pPr algn=\"~a\"/><a:r><a:rPr sz=\"~a\"/><a:t>~a</a:t></a:r></a:p>" align size word))
  (define p (open-presentation (deck-file (list (sheet "sld" (shape #:look (form "rect") #:body (string-append "<a:bodyPr/>" (said "ctr" 2000 "one") (said "r" 3000 "two"))))))))
  (define (looks-of new above)
    (for/list ([l (hash-ref (frame-attrs (presentation-frame (slide-file-with-words p slide place "one\ntwo" new #:above above) slide place)) 'looks)])
      (cons (paragraph-look-align l) (hash-ref (paragraph-look-end l) 'size))))
  (check-equal? (second (looks-of "one\n\ntwo" #f)) '(center . 20.0))
  (check-equal? (second (looks-of "one\n\ntwo" 5)) '(right . 30.0))
  (check-equal? (second (looks-of "one\n\n\ntwo" 6)) '(right . 30.0))
  (check-equal? (first (looks-of "\none\ntwo" 1)) '(center . 20.0)))
