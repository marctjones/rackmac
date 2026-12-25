#lang racket/base
;; A deck of 100 slides, each with words and a picture, without a window on the screen: opening it, going to the next slide, a letter typed in a title
;; until the slide has it, and Save. Run:
;;   racket rackmac-shell/bench/slides.rkt [SLIDES]
(require "headless.rkt" "made.rkt" racket/list racket/match racket/string
         (only-in "../../rally/rally/element.rkt" element-data element-type element-type-name property)
         (only-in "../../rally/rally/test.rkt" click! find press! type!)
         "../slides.rkt")
(define count (match (current-command-line-arguments) [(vector n) (string->number n)] [_ 100]))
(define deck (large-deck count))
(define (large) (the-shown (lambda (e) (eq? (element-type-name (element-type e)) 'slide-canvas))))
(define (at) (property (large) 'index))
;; The slide is drawn with all of its pictures.
(define (whole?) (frame!) (let ([kept (and (large) (hash-ref (element-data (large)) 'kept #f))]) (and kept (vector-ref kept 2))))
(define (title) (shown-slide-title (property (large) 'shown) 0))

(printf "Racket ~a. Milliseconds. A deck of ~a slides.\n" (version) count)
(define opened
  (for/list ([i 4])
    (define path (put! (format "talk ~a.pptx" i) deck))
    (collect-garbage)
    (define view #f)
    (define time (timed (lambda () (set! view (open! path)) (soon "the slides" (lambda () (and (large) (eq? (large) (focused)) (whole?)))))))
    (settle!)
    (list time view path)))
(row "opening the first" (list (first (first opened))))
(row "opening another" (map first (rest opened)))
(match-define (list _ view path) (last opened))

(define (next!)
  (define to (add1 (at)))
  (begin0 (timed (lambda () (press! shell 'right) (soon "the next slide" (lambda () (and (= (at) to) (whole?)))))) (settle!)))
(row "the next slide" (for/list ([_ (min 40 (sub1 count))]) (next!)))

(press! shell 'home)
(soon "the first slide" (lambda () (and (= (at) 0) (whole?))))
(define (into-title!)
  (click! (find shell #:role 'image #:name #rx"^Slide 1 of"))
  (soon "the box" (lambda () (not (eq? (focused) (large)))))
  (press! shell 'end)
  (settle!))
(define (letter!)
  (define before (string-length (title)))
  (begin0 (timed (lambda () (type! shell "x") (soon "the letter" (lambda () (> (string-length (title)) before))) (frame!))) (settle!)))
(into-title!)
(row "the first letter in a title" (list (letter!)))
(row "a later letter" (for/list ([_ 20]) (letter!)))
(row "Save" (for/list ([_ 5]) (void (letter!)) (collect-garbage) (timed (lambda () (saved! view path)))))
(for ([c (complaints)]) (eprintf "  ~a\n" c))
(exit 0)
