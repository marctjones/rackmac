#lang racket/base
;; Keynote files, made here by hand as docs/IWORK.md describes them. None is from Keynote.
(require rackunit racket/list racket/string "../keynote.rkt" (except-in "../../rackmac-flow/main.rkt" cell table) (rename-in "../../rackmac-slides/main.rkt" [rect box]) "build.rkt")

(define (color r g b [a 1.0]) `((1 1) (3 ,r) (4 ,g) (5 ,b) (6 ,a)))
(define (point x y) `((1 ,x) (2 ,y)))
;; A path, made in so wide and so high a box. steps: (list kind x y ...), the kind as in the file.
(define (path width height . steps)
  (define (points l) (if (null? l) '() (cons (point (first l) (second l)) (points (cddr l)))))
  `((5 ((2 ,(point width height)) (3 ((1 ,@(for/list ([s steps]) `((1 ,(car s)) ,@(if (null? (cdr s)) '() `((2 ,@(points (cdr s))))))))))))))
(define (plain-style color) `((11 ((1 ((3 ((2 1) (6 ((1 5))) (9 ,color)))))))))
(define styles
  `((20 2022 ((1 ((1 "Title"))) (11 ((3 40.0) (5 "HelveticaNeue-Bold") (7 ,(color 1.0 1.0 1.0)))) (12 ((1 2)))))
    (21 2022 ((1 ((1 "Body"))) (11 ((3 20.0) (5 "Georgia"))) (12 ((13 ((1 0) (2 1.5))) (21 6.0) (20 3.0)))))
    (30 2023 ((1 ((1 "Bullet"))) (11 2 2) (12 1.0 1.0) (13 0.0 20.0) (16 "\u2022" "-")))
    ;; a slide's style, and one that takes after it
    (40 9 ((1 ((1 "Slide"))) (11 ((1 ((1 ,(color 0.0 0.0 1.0))))))))
    (41 9 ((1 ((3 ((1 40)))))))
    ;; a shape's
    (50 2025 ((1 ((1 ((1 "Shape"))) (11 ((1 ((1 ,(color 1.0 0.0 0.0)))) (2 ((1 ,(color 0.0 0.0 0.0)) (2 2.0) (6 ((1 0) (4 4.0 2.0))))) (3 0.5)))))
              (11 ((2 1) (6 ((1 10.0) (2 5.0) (3 10.0) (4 5.0)))))))
    (51 2025 ((1 ((1 ((3 ((1 50))))) (11 ((3 1.0)))))))))
(define (text n words . more) `(,n 2001 ((3 ,words) ,@more)))
(define v
  (read-keynote
   (keynote-file
    `((#f (1 ((1 41))) (5 ((1 10))) (6 ((1 11))) (17 ((1 700))) (27 ((1 60))) (42 ,@(ref 11 10 12 13)))
      (#t (1 ((1 40))) (42 ,@(ref 14)))
      (#f (1 ((1 40))) (2 ((1 90))) (17 ((1 700))) (42 ,@(ref 15 16))))
    `(,@styles
      ;; the layout: a place for a title, which is only a hint, and a band
      (700 5 ((1 ((1 40))) (42 ,@(ref 70 71))))
      (70 7 ,(placeholder 2 (geometry 1.0 1.0 9.0 9.0) 80)) ,(text 80 "Slide Title")
      (71 2011 ,(text-shape (geometry 0.0 550.0 800.0 50.0) #f #:style 50))
      (10 7 ,(placeholder 2 (geometry 40.0 30.0 700.0 80.0) 81)) ,(text 81 "Results" `(5 ,(runs '(0 20))))
      (11 7 ,(placeholder 3 (geometry 40.0 120.0 700.0 400.0) 82))
      ,(text 82 "First\nWithin\nA\u2028B" `(5 ,(runs '(0 21))) `(7 ,(runs '(0 30))) `(6 ,(numbers '(0 0) '(6 1) '(13 0))))
      (12 2011 ,(text-shape (geometry 100.0 200.0 100.0 60.0) 83 #:style 51 #:more '((8 "A box"))
                            #:path (path 10.0 10.0 '(1 0.0 0.0) '(2 10.0 0.0) '(4 10.0 5.0 5.0 10.0 0.0 10.0) '(5) '(1 0.0 0.0))))
      ,(text 83 "Hi")
      ;; the slide's number
      (13 7 ,(placeholder 1 (geometry 700.0 560.0 50.0 20.0) 84)) ,(text 84 "\uFFFC" `(9 ,(runs '(0 85)))) (85 2043 ((1 ()) (2 0)))
      (60 15 ((1 ((1 61))))) ,(text 61 "Say hello\nand go on")
      (14 2011 ,(text-shape (geometry 0.0 0.0 10.0 10.0) 86)) ,(text 86 "Left out")
      (15 7 ,(placeholder 1 (geometry 700.0 560.0 50.0 20.0) 84))
      (16 5021 ((1 ((1 ,(geometry 1.0 2.0 3.0 4.0))))))))))
(define slides (deck-slides (slides-view-deck v)))
(define (words f) (flow-text (frame-content f)))
(define (look f key) (hash-ref (frame-attrs f) key))
(define (lost v id) (for/list ([l (slides-view-losses v)] #:when (eqv? id (flow-loss-node l))) (flow-loss-what l)))

(test-case "slides in order, with their words, notes and numbers"
  (check-equal? (length slides) 3)
  (check-equal? (map slide-title slides) '("Results" "" ""))
  (check-equal? (map (lambda (s) (hash-ref (slide-attrs s) 'hidden?)) slides) '(#f #t #f))
  (check-equal? (flow-text (slide-notes (first slides))) "Say hello\nand go on")
  (check-equal? (map frame-kind (slide-frames (first slides))) '(body title shape shape) "the lowest first")
  (check-equal? (words (last (slide-frames (first slides)))) "1")
  (check-equal? (words (first (slide-frames (third slides)))) "2" "a slide that is left out has no number")
  (check-equal? (frame-box (second (slide-frames (first slides)))) (box 40.0 30.0 700.0 80.0)))

(test-case "a paragraph's look and a letter's"
  (define title (first (flow-doc-blocks (frame-content (second (slide-frames (first slides)))))))
  (check-equal? (hash-ref (node-attrs title) 'align) 'center)
  (define marks (inline-marks (first (text-block-content title))))
  (check-equal? (for/list ([k '(size font color bold)]) (hash-ref marks k)) '(40.0 "Helvetica Neue" "#ffffff" #t))
  (define body (flow-doc-blocks (frame-content (first (slide-frames (first slides))))))
  (check-equal? (for/list ([b body]) (hash-ref (node-attrs b) 'level)) '(0 1 0))
  (check-equal? (for/list ([b body]) (vector-ref (hash-ref (node-attrs b) 'bullet) 0)) '("\u2022" "-" "\u2022"))
  (check-equal? (for/list ([b body]) (list (hash-ref (node-attrs b) 'margin) (hash-ref (node-attrs b) 'indent))) '((20.0 -20.0) (40.0 -20.0) (20.0 -20.0)))
  (check-equal? (for/list ([key '(line before after)]) (hash-ref (node-attrs (first body)) key)) '((part . 1.5) (points . 6.0) (points . 3.0)))
  (check-equal? (for/list ([c (text-block-content (third body))]) (if (run? c) (run-text c) (atom-kind c))) '("A" break "B")))

(test-case "a shape's look, and what a layout puts under a slide"
  (define f (third (slide-frames (first slides))))
  (check-equal? (look f 'fill) "#ff0000" "wholly there, where the style that it takes after has half")
  (check-equal? (look f 'line) (vector 2.0 "#000000" 'dash #f #f))
  (check-equal? (look f 'outline) '((move 0.0 0.0) (line 100.0 0.0) (curve 100.0 30.0 50.0 60.0 0.0 60.0) (close)))
  (check-equal? (look f 'text-box) '(10.0 5.0 80.0 50.0))
  (check-equal? (look f 'anchor) 'middle)
  (check-equal? (look f 'alt) "A box")
  (check-equal? (hash-ref (slide-attrs (first slides)) 'background) "#0000ff" "of the style that the slide's takes after")
  (define under (hash-ref (slide-attrs (first slides)) 'under))
  (check-equal? (map words under) '("") "no hint")
  (check-equal? (look (first under) 'fill) "#80ff0000")
  (check-equal? (hash-ref (slide-attrs (second slides)) 'under) '()))

(test-case "what is not shown is said"
  (check-equal? (lost v 1) '())
  (check-equal? (lost v 3) '(chart animation))
  (check-equal? (look (last (slide-frames (third slides))) 'instead) "Chart"))

(test-case "links: to other slides, as a show goes, and out of the file"
  (define (linked n address) `(,n 2032 ((1 ((1 "x"))) (2 ,address))))
  (define (shape n address) `(,n 2011 ,(text-shape (geometry 0.0 0.0 10.0 10.0) #f #:style 50 #:more `((4 ,address)) #:path (path 10.0 10.0 '(1 0.0 0.0) '(2 10.0 0.0) '(2 10.0 10.0) '(5)))))
  (define v
    (read-keynote (keynote-file `((#f (1 ((1 40))) (42 ,@(ref 10 11 12 13))) (#f (1 ((1 40)))))
                                `(,@styles (10 2011 ,(text-shape (geometry 0.0 0.0 100.0 60.0) 15)) ,(text 15 "abcd" `(11 ,(runs '(0 20001) '(1 20002) '(2 20003) '(3 20004))))
                                  ,(linked 20001 "?slide=next") ,(linked 20002 "?slide=200") ,(linked 20003 "https://example.org/") ,(linked 20004 "?slide=nobody")
                                  ,(shape 11 "?slide=first") ,(shape 12 "?slide=201") ,(shape 13 "https://example.org/")))))
  (define frames (slide-frames (first (deck-slides (slides-view-deck v)))))
  (check-equal? (map (lambda (i) (hash-ref (inline-marks i) 'link #f)) (text-block-content (first (flow-doc-blocks (frame-content (first frames)))))) '(next (slide 2) "https://example.org/" #f))
  (check-equal? (map (lambda (f) (hash-ref (frame-attrs f) 'link #f)) frames) '(#f first (slide 2) "https://example.org/")))

(define png #"\211PNG\r\n\32\nand so on")
(test-case "pictures, groups, films, lines and tables"
  (define things
    `((40 9 ((11 ((1 ((3 ((2 3) (4 ((1 800.0) (2 1200.0))) (6 ((1 6)))))))))))
      (10 3005 ((1 ((1 ,(geometry 100.0 50.0 200.0 100.0)) (8 "A cat"))) (3 ((1 30))) (5 ((1 11))) (11 ((1 5)))))
      (11 3006 ((1 ((1 ,(geometry 50.0 0.0 100.0 80.0)))) (2 ((4 ((1 0) (2 9.0) (3 ((1 100.0) (2 80.0)))))))))
      (30 3016 ((11 ((1 ((1 ,(color 1.0 1.0 1.0)) (2 4.0) (6 ((1 1)))))))))
      (12 3008 ((1 ((1 ,(geometry 10.0 20.0 100.0 100.0)))) (2 ,@(ref 13 14))))
      (13 2011 ,(text-shape (geometry 1.0 2.0 50.0 20.0) 15)) ,(text 15 "In a group")
      (14 3007 ((1 ((1 ,(geometry 5.0 6.0 7.0 8.0))))))
      (16 2011 ,(text-shape (geometry 0.0 0.0 100.0 0.0) #f #:style 17 #:path (path 100.0 0.0 '(1 0.0 0.0) '(2 100.0 0.0))))
      (17 2025 ((1 ((1 ()) (11 ((2 ((1 ,(color 0.0 0.0 0.0)) (2 1.0) (6 ((1 1)))))))))))
      ,@(table 500 "Costs" 2 2 `((0 (0 . ,(cell 3 3 1))) (1 (1 . ,(cell 2 1 (real->floating-point-bytes 12.5 8 #f))))) #:lists '((4 ((1 1) (3 "Item")))))))
  (define v (read-keynote (keynote-file `((#f (1 ((1 40))) (42 ,@(ref 10 12 16 500 999999)))) things #:data (list (list 5 "cat.png" png) (list 6 "wall.jpg" #"\377\330 wall")))))
  (define s (first (deck-slides (slides-view-deck v))))
  (define pictures (hash-ref (deck-meta (slides-view-deck v)) 'pictures))
  (define-values (cat grouped film line costs) (apply values (slide-frames s)))
  (check-equal? (frame-box cat) (box 150.0 50.0 100.0 80.0) "as much of it as its mask shows")
  (check-equal? (look cat 'crop) '(0.25 0.0 0.25 0.2))
  (check-equal? (look cat 'line) (vector 4.0 "#ffffff" 'solid #f #f))
  (check-equal? (hash-ref pictures (frame-content cat)) png)
  (define behind (hash-ref (slide-attrs s) 'background))
  (check-equal? (hash-ref pictures (second behind)) #"\377\330 wall")
  (check-equal? (third behind) '(0.0 0.25 0.0 0.25) "all of the slide, and its form as it was")
  (check-equal? (frame-box grouped) (box 11.0 22.0 50.0 20.0))
  (check-equal? (look film 'instead) "Film")
  (check-equal? (list (look line 'fill) (map car (look line 'outline))) '(#f (move line)))
  (define its (first (flow-doc-blocks (frame-content costs))))
  (check-equal? (map (lambda (r) (map (lambda (c) (string-join (map (lambda (b) (string-append* (map run-text (text-block-content b)))) (cell-children c)) "/")) (row-cells r))) (table-rows its)) '(("Item" "") ("" "12.5")))
  (check-equal? (remove-duplicates (lost v 1)) '(mask film table-lines object)))

(test-case "cells that are one, over a whole row too, and a caption"
  (define node '((1 67) (40 ((3 ((1 0) (2 1))) (4 ((1 0) (2 1)))))))
  (define formula `((1 ((1 ,node)))))
  (define merged `(47 ((2 ((3 ((2 ,formula))))))))
  (define v
    (read-keynote
     (keynote-file `((#f (42 ,@(ref 500 10))) (#f (42 ,@(ref 20))))
                   `(,@(table 500 "Costs" 3 2 `((0 (0 . ,(cell 3 3 1))) (2 (1 . ,(cell 3 3 1)))) #:lists '((4 ((1 1) (3 "Item")))) #:more (list merged))
                     (10 3005 ((1 ((1 ,(geometry 0.0 0.0 10.0 10.0)) (10 ((1 12))) (11 ((1 13))) (12 #t))) (11 ((1 5)))))
                     (12 633 ((1 ((4 ((1 14))))))) (13 633 ((1 ((4 ((1 15))))))) ,(text 14 "Hidden title") ,(text 15 "Our cat")
                     (20 2011 ,(text-shape (geometry 0.0 0.0 10.0 10.0) 15)))
                   #:data (list (list 5 "cat.png" png)))))
  (define its (first (flow-doc-blocks (frame-content (first (slide-frames (first (deck-slides (slides-view-deck v)))))))))
  (check-equal? (map (lambda (r) (map (lambda (c) (list (cell-colspan c) (cell-rowspan c))) (row-cells r))) (table-rows its)) '(((2 2)) () ((1 1) (1 1))))
  (check-equal? (map flow-loss-detail (filter (lambda (l) (eq? 'caption (flow-loss-what l))) (slides-view-losses v))) '("The title or caption \u201COur cat\u201D is not shown."))
  (check-equal? (length (deck-slides (slides-view-deck v))) 2))

(test-case "a picture that is only in Keynote gives its colour"
  (define v (read-keynote (keynote-file '((#f (1 ((1 40))))) `((40 9 ,(plain-style (color 0.0 1.0 0.0)))) #:data (list (list 5 "" #"")))))
  (check-equal? (hash-ref (slide-attrs (first (deck-slides (slides-view-deck v)))) 'background) "#00ff00")
  (check-equal? (lost v 1) '(picture)))

(test-case "a slide that is missing is said to be, and the others show"
  (define v (read-keynote (keynote-file `((#f (42 ,@(ref 10))) (#f (42 ,@(ref 10)))) `((10 2011 ,(text-shape (geometry 0.0 0.0 10.0 10.0) 11)) ,(text 11 "Here")))))
  (check-equal? (deck-text (slides-view-deck v)) "Here\n\nHere")
  (define w (read-keynote (keynote-file '((#f)) '((100 77 ())))))
  (check-equal? (lost w 1) '(slide)))

(test-case "empty and damaged files"
  (check-not-exn (lambda () (check-keynote (empty-keynote-bytes))))
  (check-equal? (deck-slides (slides-view-deck (read-keynote (empty-keynote-bytes)))) '())
  (check-exn exn:fail:user? (lambda () (check-keynote #"not at all")))
  (check-exn #rx"Pages" (lambda () (check-keynote (pages-file '()))))
  (random-seed 606)
  (define (node x) `((1 ,(point x 0.0)) (2 ,(point x 1.0)) (3 ,(point x 2.0)) (4 1)))
  (define curved `((8 ((1 ((1 ,(node 0.0) ,(node 5.0)) (2 1))) (2 ,(point 10.0 10.0))))))
  (for ([_ 400])
    (define b (keynote-file `((#f (1 ((1 41))) (17 ((1 700))) (27 ((1 60))) (42 ,@(ref 10 11 12 500))) (#f (42 ,@(ref 12))))
                            `(,@styles (700 5 ((1 ((1 40))) (42 ,@(ref 12)))) (60 15 ((1 ((1 82)))))
                              (10 7 ,(placeholder 2 (geometry 40.0 30.0 700.0 80.0) 82)) ,(text 82 "First\nWithin" `(5 ,(runs '(0 21))) `(7 ,(runs '(0 30))) `(6 ,(numbers '(0 0) '(6 1))))
                              (11 3005 ((1 ((1 ,(geometry 1.0 2.0 30.0 40.0)))) (5 ((1 13))) (11 ((1 5))))) (13 3006 ((1 ((1 ,(geometry 1.0 2.0 3.0 4.0))))))
                              (12 2011 ,(text-shape (geometry 1.0 2.0 30.0 40.0) 82 #:style 50 #:path curved))
                              ,@(table 500 "Costs" 1 1 `((0 (0 . ,(cell 2 1 (real->floating-point-bytes 12.5 8 #f)))))))
                            #:data (list (list 5 "cat.png" png)) #:damage (some-damage 5)))
    (check-not-exn (lambda () (with-handlers ([exn:fail:user? void]) (read-keynote b))))))

(test-case "what is turned: a shape's words, a picture that is cut, and what is in a group"
  (define (turned degrees . place) (append (apply geometry place) `((4 ,degrees))))
  (define v
    (read-keynote
     (keynote-file `((#f (1 ((1 40))) (42 ,@(ref 10 12 16))))
                   `(,@styles
                     (10 2011 ,(text-shape (turned -90.0 100.0 200.0 100.0 60.0) 11 #:style 51)) ,(text 11 "Up")
                     ;; the right half of a picture that is turned a quarter with the clock
                     (12 3005 ((1 ((1 ,(turned -90.0 100.0 100.0 200.0 100.0)))) (5 ((1 13))) (11 ((1 5)))))
                     (13 3006 ((1 ((1 ,(geometry 100.0 0.0 100.0 100.0)))) (2 ((4 ((1 0) (2 9.0) (3 ((1 100.0) (2 100.0)))))))))
                     (16 3008 ((1 ((1 ,(turned 180.0 0.0 0.0 100.0 100.0)))) (2 ,@(ref 17))))
                     (17 2011 ,(text-shape (geometry 0.0 0.0 40.0 20.0) 18)) ,(text 18 "In a group"))
                   #:data (list (list 5 "cat.png" png)))))
  (define-values (up cat grouped) (apply values (slide-frames (first (deck-slides (slides-view-deck v))))))
  (check-equal? (look up 'text-turn) 90.0)
  (define (near a b) (for ([a a] [b b]) (check-= a b 0.001)))
  (near (look up 'text-box) '(10.0 5.0 80.0 50.0))
  (define (corner f) (let ([b (frame-box f)]) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
  (near (corner cat) '(150.0 150.0 100.0 100.0))
  (check-equal? (look cat 'turn) '(90.0 #f #f))
  (check-equal? (look cat 'crop) '(0.5 0.0 0.0 0.0))
  (near (corner grouped) '(60.0 80.0 40.0 20.0))
  (check-equal? (look grouped 'text-turn) 180.0)
  (check-false (memq 'turned (lost v 1))))
