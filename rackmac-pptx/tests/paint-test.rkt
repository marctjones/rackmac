#lang racket/base
;; The fill of a shape and of a table's cell, and the colour and width of a line. The files are made here.
(require rackunit racket/list racket/string "../main.rkt" "../file.rkt" "../paint.rkt" "../things.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-slides/main.rkt" "../../rackmac-flow/main.rkt" "build.rkt" "deck.rkt")

(define (frame-now q) (last (slide-frames (first (deck-slides (deck-of q))))))
(define (with thing) (with-slide-thing p (slide-name 1) thing))
(define (place q) (list (car (last (hash-ref (slide-attrs (first (deck-slides (deck-of q)))) 'things)))))
(define (painted q change [where (place q)])
  (define r (saved (with-slide-paint q (slide-name 1) where change)))
  (check-whole r (format "~s" change))
  r)
(define (its q key) (hash-ref (frame-attrs (frame-now q)) key #f))

(test-case "a shape gets a fill and a line of another color, width, and none"
  (define q (with '(shape . "rect")))
  (define red (painted q '(fill . "#ff0000")))
  (check-equal? (its red 'fill) "#ff0000")
  (check-equal? (its red 'line) (its q 'line) "its line stays")
  (check-equal? (its (painted red '(fill . "#00FF00")) 'fill) "#00ff00")
  (check-false (its (painted red '(fill . none)) 'fill))
  (define lined (painted (painted red '(line . "#0000ff")) '(line-width . 3)))
  (check-equal? (list (vector-ref (its lined 'line) 0) (vector-ref (its lined 'line) 1) (its lined 'fill)) '(3.0 "#0000ff" "#ff0000"))
  (check-false (its (painted lined '(line . none)) 'line))
  (check-equal? (vector-ref (its (painted (painted lined '(line . none)) '(line . "#123456")) 'line) 0) 3.0 "its width was kept"))

(test-case "a shape that was filled with the slide's background gets the color"
  (define old (deck-file (list (sheet "sld" (string-replace (shape #:look (string-append (box 0 0 9 9) (rect-form "rect"))) "<p:sp>" "<p:sp useBgFill=\"1\">")))))
  (define p (open-presentation old))
  (define now (frame-now (with-slide-paint p "ppt/slides/slide1.xml" (place p) '(fill . "#00ff00"))))
  (check-equal? (hash-ref (frame-attrs now) 'fill) "#00ff00"))
(test-case "a text box, a line and a picture"
  (check-equal? (its (painted (with 'text-box) '(fill . "#ffff00")) 'fill) "#ffff00")
  (check-equal? (vector-ref (its (painted (with 'line) '(line . "#ff0000")) 'line) 1) "#ff0000")
  (check-exn #rx"Line Color" (lambda () (painted (with 'line) '(fill . "#ff0000"))))
  (define q (with (list 'picture #"\211PNG\r\n\32\none" '(10 . 10))))
  (painted q '(line . "#ff0000"))
  (check-exn #rx"no fill" (lambda () (painted q '(fill . "#ff0000")))))

(test-case "a cell of a table"
  (define q (with '(table 2 2)))
  (define (cells q) (append-map row-cells (table-rows (first (flow-doc-blocks (frame-content (frame-now q)))))))
  (define r (painted q '(fill . "#ff0000") (hash-ref (cell-attrs (fourth (cells q))) 'place)))
  (check-equal? (hash-ref (cell-attrs (fourth (cells r))) 'fill) "#ff0000")
  (check-equal? (hash-ref (cell-attrs (first (cells r))) 'fill) (hash-ref (cell-attrs (first (cells q))) 'fill))
  (check-exn #rx"Choose a shape" (lambda () (painted q '(fill . "#ff0000"))))
  (check-exn #rx"changed since" (lambda () (painted q '(fill . "#ff0000") '(77)))))
